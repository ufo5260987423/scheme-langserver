(library (scheme-langserver util hashtable)
  (export hashtable->alist alist->hashtable)
  (import (chezscheme))

(define (hashtable->alist table)
  (let-values ([(keys values) (hashtable-entries table)])
    (let loop ([index 0] [result '()])
      (if (>= index (vector-length keys))
        result
        (loop (+ index 1)
          (cons (cons (vector-ref keys index) (vector-ref values index)) result))))))

(define (alist->hashtable items hash-function equivalence-predicate)
  (let ([table (make-hashtable hash-function equivalence-predicate)])
    (for-each
      (lambda (item)
        (hashtable-set! table (car item) (cdr item)))
      items)
    table))
)
