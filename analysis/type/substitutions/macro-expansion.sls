(library (scheme-langserver analysis type substitutions macro-expansion)
  (export type:expand-and-infer
    type:expansion-retention-info)
  (import
    (chezscheme)

    (scheme-langserver util path)

    (scheme-langserver virtual-file-system index-node)
    (scheme-langserver virtual-file-system document)

    (scheme-langserver analysis identifier reference)
    (scheme-langserver analysis identifier expander chez-ir)
    (scheme-langserver analysis identifier expander ir-auto-route))

;;; Expand macro calls with Chez, build a virtual document from the
;;; reconstructed annotated expansion, run the real type generator, and copy
;;; substitutions back by source position. This is macro-agnostic.
;;; run-generator is injected to avoid a generator/router/module import cycle.
;;;
;;; Lazy substitutions can point into virtual trees, so retain one virtual
;;; document per real document and call-site span. Re-derivation replaces the
;;; old tree; changing the document text invalidates all of its spans. Total
;;; retention is bounded by live documents and their macro call sites.

(define private:retention (make-eq-hashtable))
;;;real document -> (text-object . span-ht); span-ht: (start . end) ->
;;;virtual document
(define private:virtual-documents (make-eq-hashtable))

(define (private:drop-virtual! virtual-document)
  (hashtable-delete! private:virtual-documents virtual-document))

(define (type:expansion-retention-info)
  ;; virtual-docs must equal span-entries and remain flat across refreshes.
  (let ([span-total 0])
    (let-values ([(keys entries) (hashtable-entries private:retention)])
      (vector-for-each
        (lambda (entry) (set! span-total (+ span-total (hashtable-size (cdr entry)))))
        entries))
    `((real-docs . ,(hashtable-size private:retention))
      (virtual-docs . ,(hashtable-size private:virtual-documents))
      (span-entries . ,span-total))))

(define (private:retain! real-document call-start call-end virtual-document)
  (let* ([text (document-text real-document)]
      [entry (hashtable-ref private:retention real-document #f)]
      [span-ht
        (if (and entry (eq? text (car entry)))
          (cdr entry)
          (begin
            (when entry
              (vector-for-each private:drop-virtual! (hashtable-values (cdr entry))))
            (let ([ht (make-hashtable equal-hash equal?)])
              (hashtable-set! private:retention real-document (cons text ht))
              ht)))])
    (let ([previous (hashtable-ref span-ht (cons call-start call-end) #f)])
      (when previous
        (private:drop-virtual! previous))
      (hashtable-set! span-ht (cons call-start call-end) virtual-document))))

(define (private:copy-substitutions! virtual-node real-document path start end)
  ;; Copy substitutions at source positions within the original call site.
  (let ([ann (index-node-datum/annotations virtual-node)])
    (if (and (annotation? ann)
            (let ([src (annotation-source ann)])
              (and (source-object? src)
                (string=? path (source-file-descriptor-path (source-object-sfd src))))))
      (let ([bias (source-object-bfp (annotation-source ann))])
        (if (and (>= bias start) (< bias end))
          (let* ([subs (index-node-substitution-list virtual-node)]
              [real-node (pick-index-node-from
                          (document-index-node-list real-document) bias)])
            (if (and (index-node? real-node) (pair? subs))
              (begin
                (for-each
                  (lambda (sub) (extend-index-node-substitution-list real-node sub))
                  subs)
                (length subs))
              0))
          0))
      0)))

(define (private:back-propagate! virtual-node real-document path start end)
  (let ([here (private:copy-substitutions! virtual-node real-document path start end)])
    (+ here
      (apply +
        (map
          (lambda (child)
            (private:back-propagate! child real-document path start end))
          (index-node-children virtual-node))))))

(define (private:build-index-tree parent ann)
  ;; Preserve the reconstructed tree exactly; init-index-node's reader-oriented
  ;; filtering and compound deduplication can drop rebuilt subtrees.
  (let* ([src (annotation-source ann)]
      [node (make-index-node parent
              (source-object-bfp src) (source-object-efp src)
              ann #f '() '() '() '())]
      [expr (annotation-expression ann)])
    (when (pair? expr)
      (index-node-children-set! node
        (let loop ([es expr] [acc '()])
          (cond
            [(null? es) (reverse acc)]
            [(annotation? (car es))
              (loop (cdr es)
                (cons (private:build-index-tree node (car es)) acc))]
            ;; Bare literal data does not become a node.
            [else (loop (cdr es) acc)]))))
    node))

(define (private:node-head node)
  (let ([a (index-node-datum/annotations node)])
    (if (annotation? a)
      (let ([e (annotation-expression a)])
        (cond
          [(symbol? e) e]
          [(and (pair? e) (annotation? (car e)))
            (let ([h (annotation-expression (car e))])
              (and (symbol? h) h))]
          [else #f]))
      #f)))

(define (private:register-bindings! virtual-document node)
  ;; The virtual tree has no identifier pass. Register local binders on the
  ;; binding form's import list so uses resolve through the parent chain.
  (let ([head (private:node-head node)]
      [children (index-node-children node)])
    (cond
      [(and (memq head '(let let* letrec letrec*))
            (>= (length children) 2))
        (let ([bindings (cadr children)])
          (when (index-node? bindings)
            (for-each
              (lambda (pair)
                (let ([pcs (index-node-children pair)])
                  (when (and (pair? pcs)
                          (index-node-symbol? (car pcs)))
                    (let* ([binder (car pcs)]
                        [reference
                          (make-identifier-reference
                            (index-node-expression binder)
                            virtual-document binder binder
                            '() 'variable '() '() '())])
                      (index-node-references-import-in-this-node-set! node
                        (append (index-node-references-import-in-this-node node)
                          (list reference)))))))
              (index-node-children bindings))))]
      [(and (eq? head 'case-lambda) (pair? children))
        (for-each
          (lambda (clause)
            (let ([ccs (index-node-children clause)])
              (when (and (pair? ccs) (index-node? (car ccs)))
                (let ([formals (index-node-children (car ccs))])
                  (for-each
                    (lambda (formal)
                      (when (index-node-symbol? formal)
                        (let ([reference
                                (make-identifier-reference
                                  (index-node-expression formal)
                                  virtual-document formal formal
                                  '() 'parameter '() '() '())])
                          (index-node-references-import-in-this-node-set! node
                            (append (index-node-references-import-in-this-node node)
                              (list reference))))))
                    formals)))))
          (cdr children))])
    (for-each
      (lambda (child) (private:register-bindings! virtual-document child))
      children)))

(define private:max-expansion-nodes 100000)
;; Bound each expansion during reconstruction. Over-budget raises unwind to
;; expand-call-site's guard, which negatively caches the call site.

(define (type:expand-and-infer run-generator root-library-node document call-node)
  ;; Return the number of copied substitutions, or #f for disabled/failed
  ;; expansion. Failures intentionally produce no derived substitutions.
  (if (not (ir-auto-route:enabled?))
    #f
  ;; Do not recursively expand a virtual expansion document.
  (if (hashtable-ref private:virtual-documents document #f)
    #f
    (let ([expanded
            (parameterize ([chez-ir-rebuild-budget (cons 0 private:max-expansion-nodes)])
              (ir-auto-route:expand-call-site root-library-node document call-node))])
    (and expanded
      (guard (e [else #f])
        (let* ([path (uri->path (document-uri document))]
            ;; Inherit the caller's references, including library and type
            ;; metadata, as the virtual tree's resolution context.
            [virtual-document
              (make-document
                (string-append (document-uri document) "#macro-expansion")
                (document-text document)
                (document-ordered-reference-list document))]
            ;; Provide the parent ceiling expected by rules and reference walks.
            [virtual-wrapper (make-virtual-index-node)]
            [virtual-root (private:build-index-tree virtual-wrapper expanded)]
            [_ (document-index-node-list-set! virtual-document (list virtual-root))]

            ;; Register before generation to prevent recursive expansion.
            [_ (hashtable-set! private:virtual-documents virtual-document #t)]
            [_ (private:register-bindings! virtual-document virtual-root)]
            [_ (run-generator virtual-document)]
            [start (index-node-start call-node)]
            [end (index-node-end call-node)]
            [copied (private:back-propagate! virtual-root document path start end)])
          (private:retain! document start end virtual-document)
          copied)))))))
)
