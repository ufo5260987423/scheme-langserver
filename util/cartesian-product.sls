(library (scheme-langserver util cartesian-product)
  (export cartesian-product make-cartesian-product-stream fold-stream)
  (import (rnrs))

;standard cartesian
;but here's a strange thing that: (cartesian-product '(()))=>'((())). Would this affect something?
(define (cartesian-product . lists)
  (fold-right 
    (lambda (xs ys)
      (apply append 
        (map (lambda (x)
          (map (lambda (y)
            (cons x y))
            ys))
        xs)))
    '(())
    lists))

(define make-cartesian-product-stream
  (case-lambda
    [(target-list)
      (make-cartesian-product-stream target-list (lambda () #t) (lambda (_) #t))]
    [(target-list before-yield after-yield)
      (let* ([dimensions (list->vector (map list->vector target-list))]
          [dimension-count (vector-length dimensions)]
          [indexes (make-vector dimension-count 0)])
        (let ([done?
                (let loop ([i 0])
                  (and (< i dimension-count)
                    (or (zero? (vector-length (vector-ref dimensions i)))
                      (loop (+ i 1)))))])
          (lambda ()
            (cond
              [done? #f]
              [(not (before-yield))
                (set! done? #t)
                #f]
              [else
                (let ([result
                        (let loop ([i 0] [items '()])
                          (if (= i dimension-count)
                            (reverse items)
                            (loop (+ i 1)
                              (cons
                                (vector-ref
                                  (vector-ref dimensions i)
                                  (vector-ref indexes i))
                                items))))])
                  (after-yield result)
                  (let loop ([i (- dimension-count 1)])
                    (cond
                      [(< i 0) (set! done? #t)]
                      [else
                        (let ([next (+ (vector-ref indexes i) 1)])
                          (if (< next (vector-length (vector-ref dimensions i)))
                            (vector-set! indexes i next)
                            (begin
                              (vector-set! indexes i 0)
                              (loop (- i 1)))))]))
                  result)]))))]))

(define (fold-stream stream seed procedure)
  (let loop ([accumulator seed])
    (let ([item (stream)])
      (if (not item)
        accumulator
        (call-with-values
          (lambda () (procedure accumulator item))
          (lambda (next-accumulator continue?)
            (if continue?
              (loop next-accumulator)
              next-accumulator)))))))
)