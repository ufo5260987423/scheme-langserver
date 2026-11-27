(library (scheme-langserver util association)
  (export assq-ref assoc-ref assv-ref make-alist)
  (import (rnrs))

(define (assq-ref alist key)
  (cond
    [(assq key alist) => cdr]
    [else #f]))

(define (assv-ref alist key)
  (cond
    [(assv key alist) => cdr]
    [else #f]))

(define (assoc-ref alist key)
  (cond
    [(assoc key alist) => cdr]
    [else #f]))

(define (make-alist . args)
  (let loop ([remaining args])
    (if (null? remaining)
      '()
      (cons
        (cons (car remaining) (cadr remaining))
        (loop (cddr remaining))))))
)
