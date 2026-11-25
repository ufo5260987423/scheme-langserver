(library (scheme-langserver virtual-file-system library-node)
  (export
    init-library-node
    delete-library-node-from-tree

    make-library-node
    library-node?
    library-node-name
    library-node-parent
    library-node-file-nodes
    library-node-file-nodes-set!
    library-node-children
    library-node-children-set!
    library-node-name->string
    walk-library)
  (import
    (rnrs)
    (scheme-langserver virtual-file-system file-node)
    (scheme-langserver virtual-file-system document))

(define-record-type library-node
  (nongenerative scheme-langserver-library-node)
  (fields
    (immutable name)
    (immutable parent)
    (mutable children)
    (mutable file-nodes))
  (protocol 
    (lambda (new)
      (case-lambda 
        [(name parent children file-nodes) (new name parent children file-nodes)]
        [(list-instance library-node virtual-file-node)
          (if (null? list-instance)
            (begin
              (library-node-file-nodes-set! library-node (append (library-node-file-nodes library-node) `(,virtual-file-node)))
              library-node)
            (let* ([head (car list-instance)]
                  [rest (cdr list-instance)]
                  [child (find 
                      (lambda (child-node) (eq? head (library-node-name child-node))) 
                      (library-node-children library-node))])
              (make-library-node
                rest 
                (if child
                  child
                  (let ([child (make-library-node head library-node '() '())])
                    (library-node-children-set! library-node 
                      (append (library-node-children library-node) `(,child)))
                    child))
                virtual-file-node)))]))))

(define (library-node-name->string target-library-node)
  (cond 
    [(null? target-library-node) ""]
    [(null? (library-node-parent target-library-node)) ""]
    [else 
      (string-append 
        (library-node-name->string (library-node-parent target-library-node))
        " "
        (private-symbol-list->string (library-node-name target-library-node)))]))

(define (private-symbol-list->string target-list)
  (cond 
    [(null? target-list) "()"]
    [(list? target-list) 
      (fold-left
        (lambda (l r) (if (equal? "" l) r (string-append l " " r)))
        ""
        (map private-symbol-list->string target-list))]
    [(symbol? target-list) (symbol->string target-list)]
    [(number? target-list) (number->string target-list)]))

(define init-library-node
  (case-lambda
    [(file-node) (init-library-node file-node 'r6rs (make-library-node '() '() '() '()))]
    [(file-node top-environment) (init-library-node file-node top-environment (make-library-node '() '() '() '()))]
    [(file-node top-environment root-library-node)
      (if (file-node-folder? file-node)
        (for-each
          (lambda (child-node) (init-library-node child-node top-environment root-library-node))
          (file-node-children file-node))
        (let ([library-identifiers-list (get-library-identifiers-list (file-node-document file-node) top-environment)])
          (if (null? library-identifiers-list)
            (make-library-node '() root-library-node file-node)
            (map
              (lambda (library-identifiers) (make-library-node library-identifiers root-library-node file-node))
              library-identifiers-list))))
      root-library-node]))

(define (delete-library-node-from-tree current-library-node)
  (when (and (null? (library-node-file-nodes current-library-node))
      (null? (library-node-children current-library-node))
      (not (null? (library-node-parent current-library-node))))
    (library-node-children-set!
      (library-node-parent current-library-node)
      (filter
        (lambda (library-node)
          (not (eq? library-node current-library-node)))
        (library-node-children (library-node-parent current-library-node))))))

(define (walk-library list-instance current-library-node)
  (if (null? list-instance)
    current-library-node
    (let* ([head (car list-instance)]
          [rest (cdr list-instance)]
          [child (find 
              (lambda (child-node) (eq? head (library-node-name child-node))) 
              (library-node-children current-library-node))])
      (if child
        (walk-library rest child)
        '()))))
)