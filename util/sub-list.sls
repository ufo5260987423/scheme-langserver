(library (scheme-langserver util sub-list)
  (export
    list-ahead-of)
  (import
    (rnrs)
    (only (srfi :1 lists) take-while))

(define (list-ahead-of list-instance item)
  (take-while
    (lambda (element) (not (equal? item element)))
    list-instance))
)
