(library (scheme-langserver analysis type substitutions rest-elements)
  (export rest-elements-substitutions-for!)
  (import
    (chezscheme)

    (scheme-langserver virtual-file-system document)
    (scheme-langserver virtual-file-system index-node)

    (scheme-langserver analysis identifier reference)
    (scheme-langserver analysis identifier util)

    (scheme-langserver util dedupe)
    (scheme-langserver util time)

    (scheme-langserver analysis type domain-specific-language interpreter)
    (scheme-langserver analysis type domain-specific-language inner-type-checker))

;; Infer dotted-rest elements for define forms from extra arguments at
;; same-document call sites and from (apply f ... rest) when rest belongs to
;; the current function. Union only solved candidates with possible values and
;; replace the unknown elastic tail in existing arrows. Other forms are out
;; of scope; failures leave the document unchanged.
;;
;; Collect applications once per document. Bound work by deadline, argument
;; subtree size and candidate count, with the interpreter sharing the same
;; deadline. Check candidate lists before append/length because they may be
;; cyclic, and visit shared/cyclic AST nodes only once.

(define PRIVATE-MAX-REST-ELEMENTS-MS-PER-DOCUMENT 50)
(define PRIVATE-MAX-REST-ELEMENT-CANDIDATES 8)
(define PRIVATE-MAX-ARG-SUBTREE-NODES 300)
(define PRIVATE-MAX-ARG-SUBSTITUTIONS 32)

(define private:budget-tag 'private:rest-elements-budget)

(define (private:check-budget! deadline)
  (when (> (current-time-ms) deadline)
    (raise private:budget-tag)))

;; Return a proper list's length below cap; reject cycles, improper tails
;; and longer lists.
(define (private:bounded-length items cap)
  (let loop ([rest items] [n 0])
    (cond
      [(null? rest) n]
      [(or (>= n cap) (not (pair? rest))) #f]
      [else (loop (cdr rest) (+ n 1))])))

(define (private:measure-arg node visited acc)
  (cond
    [(>= acc PRIVATE-MAX-ARG-SUBTREE-NODES) acc]
    [(not (index-node? node)) acc]
    [(hashtable-ref visited node #f) acc]
    [else
      (hashtable-set! visited node #t)
      (let ([with-subs
              (+ (+ acc 1)
                (min (length (index-node-substitution-list node))
                  PRIVATE-MAX-ARG-SUBSTITUTIONS))])
        (fold-left
          (lambda (a child)
            (private:measure-arg child visited a))
          with-subs
          (index-node-children node)))]))

(define (private:arg-node-light-enough? node)
  (< (private:measure-arg node (make-eq-hashtable) 0)
    PRIVATE-MAX-ARG-SUBTREE-NODES))

(define (private:filter-markers items)
  (filter
    (lambda (x) (and (not (eq? x '...)) (not (eq? x '**1))))
    items))

(define (private:drop-last items)
  (if (null? items)
    '()
    (reverse (cdr (reverse items)))))

(define (private:dedupe-atoms atoms)
  (dedupe-deduped '() atoms))

(define (private:node-resolves-to? document node symbol target-node)
  (find
    (lambda (ref) (eq? target-node (identifier-reference-index-node ref)))
    (find-available-references-for document node symbol)))

;; Keep only solved, concrete element candidates.
(define (private:interpret-arg-list arg-nodes deadline)
  (let ([environment
          (make-type:environment '()
            (make-type:resource-context deadline))])
    (apply append
      (map
        (lambda (node)
          (private:check-budget! deadline)
          (filter
            (lambda (c) (not (memq c '(something? nothing?))))
            (filter type:solved? (type:interpret-result-list node environment))))
        (filter private:arg-node-light-enough? arg-nodes)))))

;; Resolved calls to the target contribute arguments beyond its fixed prefix.
(define (private:call-site-elements document name-node name-symbol fixed-count facts deadline)
  (apply append
    (map
      (lambda (fact)
        (private:check-budget! deadline)
        (if (eq? (car fact) name-symbol)
          (let ([call-node (cadr fact)]
              [children (cddr fact)])
            (if (private:node-resolves-to? document call-node name-symbol name-node)
              (private:interpret-arg-list
                (list-tail children (min (+ 1 fixed-count) (length children)))
                deadline)
              '()))
          '()))
      facts)))

;; The item before an arrow's trailing .../**1 types every tail position.
(define (private:arrow-tail-elements ref)
  (apply append
    (map
      (lambda (arrow)
        (let* ([param (inner:lambda-param arrow)]
            [content
              (if (and (list? param) (eq? (car param) 'inner:list?))
                (inner:list-content param)
                '())]
            [items (private:filter-markers content)])
          (if (and (< (length items) (length content))
                (not (null? items)))
            (list (car (reverse items)))
            '())))
      (filter inner:lambda? (identifier-reference-type-expressions ref)))))

(define (private:apply-tail-elements document fact rest-node rest-symbol)
  (let* ([call-node (cadr fact)]
      [children (cddr fact)]
      [last-child (car (reverse children))]
      [last-expr (annotation-stripped (index-node-datum/annotations last-child))]
      [f-child (cadr children)]
      [f-expr (annotation-stripped (index-node-datum/annotations f-child))])
    (if (and (symbol? last-expr)
            (eq? last-expr rest-symbol)
            (private:node-resolves-to? document call-node last-expr rest-node)
            (symbol? f-expr))
      (apply append
        (map
          (lambda (ref) (private:arrow-tail-elements ref))
          (find-available-references-for document call-node f-expr)))
      '())))

;; (apply f ... rest) contributes f's tail element type only when rest
;; resolves to this target's own rest parameter. The ownership check avoids
;; widening every variadic function from unrelated apply calls.
(define (private:apply-elements document rest-node rest-symbol facts deadline)
  (apply append
    (map
      (lambda (fact)
        (private:check-budget! deadline)
        (if (and (eq? (car fact) 'apply) (>= (length (cddr fact)) 3))
          (private:apply-tail-elements document fact rest-node rest-symbol)
          '()))
      facts)))

;; Replace only an arrow's elastic something? tail, producing one arrow per
;; candidate. Leave known tails and non-arrow substitutions unchanged.
(define (private:rewrite-arrow item candidates)
  (cond
    [(not (inner:lambda? item)) (list item)]
    [else
      (let ([param (inner:lambda-param item)]
          [return (inner:lambda-return item)])
        (if (and (list? param) (eq? (car param) 'inner:list?))
          (let* ([content (inner:list-content param)]
              [items (private:filter-markers content)]
              [has-marker? (< (length items) (length content))])
            ;; Only an unknown tail is eligible for refinement.
            (if (and has-marker?
                  (not (null? items))
                  (eq? 'something? (car (reverse items))))
              (let ([fixed (private:drop-last items)])
                (map
                  (lambda (element)
                    `(,return <- (inner:list? ,@fixed ,element ...)))
                  candidates))
              (list item)))
          (list item)))]))

(define (private:rewrite-arrows! name-node candidates)
  (unless (null? candidates)
    (let ([substitutions (index-node-substitution-list name-node)])
      (index-node-substitution-list-set! name-node
        (apply append
          (map
            (lambda (item) (private:rewrite-arrow item candidates))
            substitutions))))))

;; fact = (head-symbol node . children), collected once per document.
;; Filter by symbol before attempting reference resolution.
(define (private:collect-application-facts document deadline)
  (let walk ([nodes (document-index-node-list document)] [acc '()] [visited (make-eq-hashtable)])
    (cond
      [(null? nodes) acc]
      [else
        (private:check-budget! deadline)
        (let* ([node (dereference-index-node (car nodes))]
            [children
              (if (and (index-node? node) (not (hashtable-ref visited node #f)))
                (begin
                  (hashtable-set! visited node #t)
                  (index-node-children node))
                '())]
            [head
              (and (not (null? children))
                (let ([e (annotation-stripped (index-node-datum/annotations (car children)))])
                  (and (symbol? e) e)))])
          (walk (append children (cdr nodes))
            (if head
              (cons (cons head (cons node children)) acc)
              acc)
            visited))])))

;; target = (name-node name-symbol fixed-count rest-node rest-symbol).
;; Collect only define forms with dotted formals, including (name . args).
(define (private:collect-rest-defines document deadline)
  (let walk ([nodes (document-index-node-list document)] [acc '()] [visited (make-eq-hashtable)])
    (cond
      [(null? nodes) acc]
      [else
        (private:check-budget! deadline)
        (let* ([node (dereference-index-node (car nodes))]
            [children
              (if (and (index-node? node) (not (hashtable-ref visited node #f)))
                (begin
                  (hashtable-set! visited node #t)
                  (index-node-children node))
                '())]
            [head
              (and (not (null? children))
                (let ([e (annotation-stripped (index-node-datum/annotations (car children)))])
                  (and (symbol? e) e)))])
          (cond
            [(and (eq? 'define head) (>= (length children) 3))
              (let* ([formals-node (cadr children)]
                  [formals (annotation-stripped (index-node-datum/annotations formals-node))]
                  [formals-children (index-node-children formals-node)]
                  [name-node (and (pair? formals-children) (car formals-children))]
                  [rest-node (and (pair? formals-children) (car (reverse formals-children)))])
                (walk (append children (cdr nodes))
                  (if (and (pair? formals)
                        (not (list? formals))
                        (symbol? (car formals))
                        (index-node? name-node)
                        (index-node? rest-node))
                    ;; Dotted formals end with the rest symbol.
                    (cons
                      (list name-node
                        (annotation-stripped (index-node-datum/annotations name-node))
                        (- (length formals-children) 2)
                        rest-node
                        (annotation-stripped (index-node-datum/annotations rest-node)))
                      acc)
                    acc)
                  visited))]
            [(index-node? node)
              (walk (append children (cdr nodes)) acc visited)]
            [else
              (walk (cdr nodes) acc visited)]))])))

(define (private:solve-target! document target facts deadline)
  (when (< (current-time-ms) deadline)
    ;; Isolate failures per target.
    (guard (ex [else (void)])
      (let* ([name-node (car target)]
          [name-symbol (cadr target)]
          [fixed-count (caddr target)]
          [rest-node (cadddr target)]
          [rest-symbol (car (cddddr target))]
          [from-calls
            (private:call-site-elements document name-node name-symbol fixed-count facts deadline)]
          [from-applies
            (private:apply-elements document rest-node rest-symbol facts deadline)])
        ;; Validate potentially cyclic or huge lists before append/length.
        (let ([ok-calls (private:bounded-length from-calls 33)]
            [ok-applies (private:bounded-length from-applies 33)])
          (when (and ok-calls ok-applies)
            (let ([n (+ ok-calls ok-applies)])
              (when (<= n PRIVATE-MAX-REST-ELEMENT-CANDIDATES)
                (let ([candidates
                        (private:dedupe-atoms (append from-calls from-applies))])
                  (private:rewrite-arrows! name-node candidates))))))))))

(define (rest-elements-substitutions-for! document)
  (let ([deadline (+ (current-time-ms) PRIVATE-MAX-REST-ELEMENTS-MS-PER-DOCUMENT)])
    (guard (ex [else
                ;; Budget exhaustion is silent; other failures produce a
                ;; diagnosis without breaking generation.
                (unless (eq? ex private:budget-tag)
                  (append-new-diagnoses
                    document
                    `(0 0 2
                      ,(string-append "Rest-element inference warning: "
                          (if (condition? ex) (condition-message ex) "unknown"))
                      "type" "type-rest-elements-warning")))
                (void)])
      (let ([targets (private:collect-rest-defines document deadline)])
        (unless (null? targets)
          (let ([facts (private:collect-application-facts document deadline)])
            (for-each
              (lambda (target) (private:solve-target! document target facts deadline))
              targets)))))))
)
