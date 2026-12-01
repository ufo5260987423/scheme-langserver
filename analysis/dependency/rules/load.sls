(library (scheme-langserver analysis dependency rules load)
  (export file-reference-process)
  (import 
    (chezscheme) 
    (ufo-match-steer)

    (scheme-langserver util path)

    (scheme-langserver analysis identifier reference)

    (scheme-langserver virtual-file-system index-node)
    (scheme-langserver virtual-file-system document)
    (scheme-langserver virtual-file-system file-node))

;; Only compound nodes headed by a file-reference form need full matching;
;; everything else recurses directly. Both initial linkage and refresh use this
;; single traversal so their dependency sets cannot drift apart.
(define (file-reference-process root-file-node document index-node)
  (private:file-reference-process root-file-node document (uri->path (document-uri document)) index-node))

(define (private:file-reference-process root-file-node document current-absolute-path index-node)
  (let ([children (index-node-children index-node)])
    (if (and (pair? children)
          (index-node-symbol? (car children))
          (memq (index-node-expression (car children)) '(load load-library load-program include)))
      (match-index-node index-node
        [('load (:= index-node-expression (? string? path)) . rest) 
          (if (private:supported-file-reference? document index-node 'load '(chezscheme) '(rnrs) '(rnrs base) '(scheme))
            (append
              (private:target-file-node-list root-file-node current-absolute-path path)
              (private:children-file-reference-process root-file-node document current-absolute-path index-node))
            (private:children-file-reference-process root-file-node document current-absolute-path index-node))]
        [('load-library (:= index-node-expression (? string? path)) . rest) 
          (if (private:supported-file-reference? document index-node 'load-library '(chezscheme) '(rnrs) '(rnrs base) '(scheme))
            (append
              (private:target-file-node-list root-file-node current-absolute-path path)
              (private:children-file-reference-process root-file-node document current-absolute-path index-node))
            (private:children-file-reference-process root-file-node document current-absolute-path index-node))]
        [('load-program (:= index-node-expression (? string? path)) . rest) 
          (if (private:supported-file-reference? document index-node 'load-program '(chezscheme) '(rnrs) '(rnrs base) '(scheme))
            (append
              (private:target-file-node-list root-file-node current-absolute-path path)
              (private:children-file-reference-process root-file-node document current-absolute-path index-node))
            (private:children-file-reference-process root-file-node document current-absolute-path index-node))]
        [('include (:= index-node-expression (? string? path)) . rest)
          (if (and (private:library-include? index-node)
              (private:supported-file-reference? document index-node 'include '(chezscheme) '(scheme)))
            (append
              (private:target-file-node-list root-file-node current-absolute-path path)
              (private:children-file-reference-process root-file-node document current-absolute-path index-node))
            (private:children-file-reference-process root-file-node document current-absolute-path index-node))]
        [else (private:children-file-reference-process root-file-node document current-absolute-path index-node)])
      (private:children-file-reference-process root-file-node document current-absolute-path index-node))))

(define (private:library-include? index-node)
  (let ([parent (index-node-parent index-node)])
    (if (null? parent)
      #f
      (match-index-node parent
        [('library . rest) #t]
        [else #f]))))

(define (private:supported-file-reference? document index-node form . library-identifiers)
  (find
    (lambda (reference)
      (find
        (lambda (library-identifier)
          (equal? library-identifier (identifier-reference-library-identifier reference)))
        library-identifiers))
    (find-available-references-for document index-node form)))

(define (private:target-file-node-list root-file-node current-absolute-path path)
  (let ([target-file-node 
          (cond
            [(path-absolute? path) (walk-file root-file-node path)]
            [(equal? ".." (path-first path)) (walk-file root-file-node (string-append (path-parent (path-parent current-absolute-path)) "/" (path-rest path)))]
            [else (walk-file root-file-node (string-append (path-parent current-absolute-path) "/" path))])])
    (if (null? target-file-node) target-file-node `(,target-file-node))))

(define (private:children-file-reference-process root-file-node document current-absolute-path index-node)
  (apply append (map (lambda (child) (private:file-reference-process root-file-node document current-absolute-path child)) (index-node-children index-node))))
)
