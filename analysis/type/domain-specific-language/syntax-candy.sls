(library (scheme-langserver analysis type domain-specific-language syntax-candy)
  (export 
    candy:segmentable?
    candy:matchable?
    candy:match
    candy:match-left
    candy:match-left-if-possible
    candy:match-right
    
    segment?
    segment-type
    segment-tail
    make-segment)
  (import
    (chezscheme)
    (scheme-langserver util matrix))

(define-record-type segment
  (fields
    (immutable type)
    (mutable tail)))

(define (candy:segmentable? target)
  (guard (exception [else #f])
    (private-segment target)
    #t))

;returns #f -- never raises -- when either side is not segmentable
;(e.g. a template with two ... markers): private-segment signals
;"wrong rule" on those, and callers must not need a try guard just to
;ask whether two shapes match.
(define (candy:matchable? parameter-template argument-list)
  (guard (exception [else #f])
    (let* ([rest-segments (private-segment parameter-template)]
        [ready-segments (private-segment argument-list)]
        [matrix (private-segments->match-matrix rest-segments ready-segments)])
      (equal? 'skipped (vector-ref matrix 0)))))

(define (private:group-match-pairs match-segment-pairs)
  (map 
    (lambda (pair)
      `(,(segment-type (car pair)) . ,(cdr pair)))
    (reverse
      (fold-left 
        (lambda (result match-segment-pair)
          (cond 
            [(and 
              (null? result)
              (or 
                (private-is-... (car match-segment-pair))
                (private-is-**1 (car match-segment-pair))))
              `((,(car match-segment-pair) . (,(segment-type (cdr match-segment-pair)))))]
            [(null? result)
              `((,(car match-segment-pair) . ,(segment-type (cdr match-segment-pair))))]
            [(or 
              (private-is-... (car match-segment-pair))
              (private-is-**1 (car match-segment-pair)))
              (let ([last-pair (car result)]
                    [ahead (cdr result)])
                (if (equal? (segment-type (car last-pair)) (segment-type (car match-segment-pair)))
                  (cons `(,(car last-pair) . ,(append (cdr last-pair) (list (segment-type (cdr match-segment-pair))))) ahead)
                  (cons `(,(car match-segment-pair) . (,(segment-type (cdr match-segment-pair)))) result)))]
            [else (cons `(,(car match-segment-pair) . ,(segment-type (cdr match-segment-pair))) result)]))
        '()
        match-segment-pairs))))

(define candy:match-right 
  (case-lambda 
    [(parameter-template argument-list)
      (let ([grouped (candy:match parameter-template argument-list)])
        (apply append
          (map (lambda (pair)
                 (if (list? (cdr pair))
                   (map (lambda (ready-type) `(,(car pair) . ,ready-type)) (cdr pair))
                   (list pair)))
               grouped)))]
    [(match-segment-pairs)
      (apply append
        (map (lambda (match-segment-pair)
               (cond
                 [(and (segment? (car match-segment-pair)) (segment? (cdr match-segment-pair)))
                  (list `(,(segment-type (car match-segment-pair)) . ,(segment-type (cdr match-segment-pair))))]
                 [(and (segment? (car match-segment-pair)) (list? (cdr match-segment-pair)))
                  (map (lambda (item)
                         (if (segment? item)
                           `(,(segment-type (car match-segment-pair)) . ,(segment-type item))
                           `(,(segment-type (car match-segment-pair)) . ,item)))
                       (cdr match-segment-pair))]
                 [(and (not (segment? (car match-segment-pair))) (list? (cdr match-segment-pair)))
                  (map (lambda (item) `(,(car match-segment-pair) . ,item)) (cdr match-segment-pair))]
                 [else (list match-segment-pair)]))
             match-segment-pairs))]))

(define candy:match-left
  (case-lambda 
    [(parameter-template argument-list)
      (candy:match parameter-template argument-list)]
    [(match-segment-pairs)
      (private:group-match-pairs match-segment-pairs)]))

(define (private:match-left-segments rest-segment ready-segment matrix)
  (let* ([raw-pairs
           (private:purge-bogus-elastic-pairs
             (candy:match matrix rest-segment ready-segment 0 0)
             rest-segment)]
      [grouped (private:group-match-pairs raw-pairs)])
    ;2026-11-03 (B1/B3): an elastic template segment that consumed
    ;ZERO arguments must still be visible as an EMPTY binding (seg),
    ;not steal the previous argument's binding (trailing case) nor
    ;vanish from the bindings (mid-list case)
    (private:fill-empty-elastic-segments grouped raw-pairs rest-segment)))

(define (candy:match-left-if-possible parameter-template argument-list)
  (guard (exception [else #f])
    (let* ([rest-segments (private-segment parameter-template)]
        [ready-segments (private-segment argument-list)]
        [matrix (private-segments->match-matrix rest-segments ready-segments)])
      (and (equal? 'skipped (vector-ref matrix 0))
        (private:match-left-segments rest-segments ready-segments matrix)))))

;NOTE: a complecated case is like regexes abc+ and ab...c
(define candy:match
  (case-lambda
    [(parameter-template argument-list)
      (let* ([rest-segment (private-segment parameter-template)]
          [ready-segment (private-segment argument-list)]
          [matrix (private-segments->match-matrix rest-segment ready-segment)])
        (private:match-left-segments rest-segment ready-segment matrix))]
    [(matrix rest-segments ready-segments row-id column-id)
      (let ([rest-count (vector-length rest-segments)]
            [ready-count (vector-length ready-segments)]
            [cols (+ 1 (vector-length ready-segments))])
        (letrec ([walk
                   (lambda (r c tail)
                     (if (or (> r rest-count) (> c ready-count))
                       tail
                       (let ([current-value (matrix-take matrix cols r c)])
                         (cond
                           [(equal? current-value 'matched)
                             (cons
                               (cons (vector-ref rest-segments (- r 1))
                                 (vector-ref ready-segments (- c 1)))
                               (walk (+ r 1) c (walk r (+ c 1) tail)))]
                           [(equal? current-value 'skipped)
                             (walk (+ r 1) c (walk r (+ c 1) tail))]
                           [(equal? current-value 'unused) tail]))))])
          (walk row-id column-id '())))]))

;The matrix end-zone corner is marked 'matched whenever the LAST
;template segment is elastic (private-segments->match-matrix's
;end-zone clause), and the pair walker then reads that corner as a
;real binding. For an elastic segment that consumed ZERO arguments
;this fabricates a pair stealing the previous argument's ready
;segment (trailing ... at minimum arity), while a mid-list zero-
;consumption leaves no pair at all. A zero-consumed elastic segment
;is recognizable: its ONLY raw pair shares the ready segment with a
;non-elastic segment (a real consumption path never splits one ready
;segment between a fixed and an elastic template segment).
(define (private:purge-bogus-elastic-pairs raw-pairs rest-segments)
  (filter
    (lambda (pair)
      (let ([seg (car pair)])
        (not (and (private:elastic-segment? seg)
                  (private:zero-consumed-elastic-pair? seg pair raw-pairs)))))
    raw-pairs))

(define (private:elastic-segment? seg)
  (or (private-is-... seg) (private-is-**1 seg)))

(define (private:zero-consumed-elastic-pair? seg pair raw-pairs)
  (let ([own (filter (lambda (p) (eq? (car p) seg)) raw-pairs)])
    (and (null? (cdr own))
      (find
        (lambda (other)
          (and (not (eq? other pair))
            (not (private:elastic-segment? (car other)))
            (eq? (cdr other) (cdr pair))))
        raw-pairs))))

;append an explicit (type) empty binding for every elastic template
;segment that has no raw pair at all (zero-consumption mid-list case)
(define (private:fill-empty-elastic-segments grouped raw-pairs rest-segments)
  (let loop ([i 0] [acc grouped])
    (if (>= i (vector-length rest-segments))
      acc
      (let ([seg (vector-ref rest-segments i)])
        (loop (+ i 1)
          (if (and (private:elastic-segment? seg)
                (not (find (lambda (p) (eq? (car p) seg)) raw-pairs)))
            (cons (list (segment-type seg)) acc)
            acc))))))

(define private-segments->match-matrix
  (case-lambda 
    [(rest-segments ready-segments)
      (private-segments->match-matrix
        ;this matrix has 3 status: matched skipped and unused and it only supports stepping right→ and down↓.
        ;you can't step this matrix diagonally↘.
        (make-vector (* (+ 1 (vector-length rest-segments)) (+ 1 (vector-length ready-segments))) 'unused)
        rest-segments 
        ready-segments
        0 
        0)]
    [(matrix rest-segments ready-segments row-id column-id)
      (let ([ready-count (vector-length ready-segments)]
            [rest-count (vector-length rest-segments)]
            [cols (+ 1 (vector-length ready-segments))])
        (cond
        ;In end zone
        [(and 
            (= row-id (vector-length rest-segments)) 
            (= column-id (vector-length ready-segments)))
          (cond
            [(and (zero? row-id) (zero? column-id))
              (matrix-set! matrix cols row-id column-id 'skipped)]
            [(zero? row-id)
              '()]
            [(zero? column-id)
              ;no ready segments left: passable only when the last
              ;template segment is an elastic STAR -- it may consume
              ;ZERO arguments ('(a ...) vs '() must match; **1 is
              ;one-or-more and still fails here). Was the documented
              ;single-elastic-segment blind spot: every zero-argument
              ;call of a STAR-variadic builtin was untypeable.
              (if (private-is-... (vector-ref rest-segments (- row-id 1)))
                (matrix-set! matrix cols row-id column-id 'skipped)
                '())]
            [(or 
                (equal? 'skipped (matrix-take matrix cols (- row-id 1) column-id))
                (equal? 'skipped (matrix-take matrix cols row-id (- column-id 1))))
              (matrix-set! matrix cols row-id column-id 'matched)]
            [(or
                (and 
                  (equal? 'matched (matrix-take matrix cols (- row-id 1) column-id))
                  (private-is-**1 (vector-ref ready-segments (- column-id 1))))
                (and 
                  (equal? 'matched (matrix-take matrix cols row-id (- column-id 1)))
                  (private-is-**1 (vector-ref rest-segments (- row-id 1)))))
              (matrix-set! matrix cols row-id column-id 'matched)]
            [(or 
                (private-is-... (vector-ref rest-segments (- row-id 1)))
                (private-is-... (vector-ref ready-segments (- column-id 1))))
              (matrix-set! matrix cols row-id column-id 'matched)]
            [else '()])]
        ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
        ;In start zone
        [(and (zero? row-id) (zero? column-id)) 
          (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped)]

        ;skipped and continue at two directions
        [(and (zero? row-id) (< 0 column-id))
          (if (not (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'down))
            (if (private-is-... (vector-ref ready-segments (- column-id 1)))
              (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'right)))]
        [(and (zero? column-id) (< 0 row-id))
          (if (not (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'right))
            (if (private-is-... (vector-ref rest-segments (- row-id 1)))
              (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'down)))]

        ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
        ;In the core, a most basic idea is to recure the only one comming path,
        ;'matched means both of previous ready-segment and rest-segment are matched, not only one of them.
        ;each clause should first check itself is possible

        ;'matched
        [(and 
            (equal? 'matched (matrix-take matrix cols (- row-id 1) column-id))
            ;in this case, ... and **1 are the same
            (or 
              (private-is-**1 (vector-ref ready-segments (- column-id 1)))
              (private-is-... (vector-ref ready-segments (- column-id 1)))))
          (if (not (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'down))
            (if (or (private-is-**1 (vector-ref rest-segments (- row-id 1)))
                    (private-is-... (vector-ref rest-segments (- row-id 1))))
              (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'right)))

          (if (equal? 'unused (matrix-take matrix cols row-id column-id))
            ;here can't go down for which might leading misunderstanding semantic
            (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'right))]
        [(equal? 'matched (matrix-take matrix cols (- row-id 1) column-id))
          (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'right)]

        [(and 
            (equal? 'matched (matrix-take matrix cols row-id (- column-id 1)))
            ;in this case, ... and **1 are the same
            (or 
              (private-is-**1 (vector-ref rest-segments (- row-id 1)))
              (private-is-... (vector-ref rest-segments (- row-id 1)))))
          (if (not (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'right))
            (if (or (private-is-**1 (vector-ref ready-segments (- column-id 1)))
                    (private-is-... (vector-ref ready-segments (- column-id 1))))
              (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'down)))

          (if (equal? 'unused (matrix-take matrix cols row-id column-id))
            ;here can't go down for which might leading misunderstanding semantic
            (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'down))]
        [(equal? 'matched (matrix-take matrix cols row-id (- column-id 1)))
          (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'down)]

        ;'skipped
        ;'skipped means both of previous ready-segment and rest-segment are skipped, not only one of them,
        ;and current segments are innocent. Whicn means that ... and **1 won't skip ... items.
        ;So, **1 , ... and trivial segments are supposed to get matched here and seperately go to different directions.
        [(and 
            (equal? 'skipped (matrix-take matrix cols (- row-id 1) column-id))
            (private-is-**1 (vector-ref ready-segments (- column-id 1))))
          (if (not (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'down))
            (if (or (private-is-**1 (vector-ref rest-segments (- row-id 1)))
                    (private-is-... (vector-ref rest-segments (- row-id 1))))
              (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'right)))
          ;can't skipped!
          ; (if (equal? 'unused (matrix-take row-id column-id))
          ;   (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'right))
        ]
        [(and 
            (equal? 'skipped (matrix-take matrix cols (- row-id 1) column-id))
            (private-is-... (vector-ref ready-segments (- column-id 1))))
          (if (not (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'down))
            (if (or (private-is-**1 (vector-ref rest-segments (- row-id 1)))
                    (private-is-... (vector-ref rest-segments (- row-id 1))))
              (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'right)))
          (if (equal? 'unused (matrix-take matrix cols row-id column-id))
            ;here won't involve misunderstandings
            (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'right))]
        [(equal? 'skipped (matrix-take matrix cols (- row-id 1) column-id))
          (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'right)]

        [(and 
            (equal? 'skipped (matrix-take matrix cols row-id (- column-id 1)))
            (private-is-**1 (vector-ref rest-segments (- row-id 1))))
          (if (not (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'right))
            (if (or (private-is-**1 (vector-ref ready-segments (- column-id 1)))
                    (private-is-... (vector-ref ready-segments (- column-id 1))))
              (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'down)))
          ;can't be skipped!
          ; (if (equal? 'unused (matrix-take row-id column-id))
          ;   (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'down))
        ]
        [(and 
            (equal? 'skipped (matrix-take matrix cols row-id (- column-id 1)))
            (private-is-... (vector-ref rest-segments (- row-id 1))))
          (if (not (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'right))
            (if (or (private-is-**1 (vector-ref ready-segments (- column-id 1)))
                    (private-is-... (vector-ref ready-segments (- column-id 1))))
              (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'down)))
          (if (equal? 'unused (matrix-take matrix cols row-id column-id))
            ;here won't involve misunderstanding
            (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'skipped 'down))]
        [(equal? 'skipped (matrix-take matrix cols row-id (- column-id 1)))
          (private-next-step-ok? matrix rest-segments ready-segments row-id column-id 'matched 'down)]

        ;debug
        ; [else 
        ;   (pretty-print '??)
        ;   (pretty-print (vector-ref ready-segments (- column-id 1)))
        ;   (pretty-print (vector-ref rest-segments (- row-id 1)))
        ;   (pretty-print (matrix-take matrix cols (- row-id 1) column-id))
        ;   (pretty-print (matrix-take matrix cols row-id (- column-id 1)))
        ; ]
      )
      matrix)]))

(define private-next-step-ok? 
  (case-lambda 
    [(matrix rest-segments ready-segments row-id column-id status) 
      (if (private-next-step-ok? matrix rest-segments ready-segments row-id column-id status 'right)
        #t
        (private-next-step-ok? matrix rest-segments ready-segments row-id column-id status 'down))]
    [(matrix rest-segments ready-segments row-id column-id status direction)
      (let ([ready-count (vector-length ready-segments)]
            [rest-count (vector-length rest-segments)]
            [cols (+ 1 (vector-length ready-segments))])
        (cond 
          [(and (equal? 'right direction) (< column-id ready-count))
            (matrix-set! matrix cols row-id column-id status)
            (private-segments->match-matrix matrix rest-segments ready-segments row-id (+ column-id 1))
            (if (equal? 'unused (matrix-take matrix cols row-id (+ column-id 1)))
              (matrix-set! matrix cols row-id column-id 'unused))
            (not (equal? 'unused (matrix-take matrix cols row-id column-id)))]
          [(and (equal? 'down direction) (< row-id rest-count))
            (matrix-set! matrix cols row-id column-id status)
            (private-segments->match-matrix matrix rest-segments ready-segments (+ row-id 1) column-id)
            (if (equal? 'unused (matrix-take matrix cols (+ row-id 1) column-id))
              (matrix-set! matrix cols row-id column-id 'unused))
            (not (equal? 'unused (matrix-take matrix cols row-id column-id)))]
          [else #f]))]))

(define (private-is-... segment) 
  (equal? '... (segment-tail segment)))

(define (private-is-**1 segment) 
  (equal? '**1 (segment-tail segment)))


(define (private:compute-segment rule-list)
  (list->vector 
    (reverse
      (fold-left
        (lambda (result current-rule)
          (if (or 
              (equal? current-rule '...) 
              (equal? current-rule '**1))
            (if (null? result)
              (raise "wrong rule")
              (let ([current-segment (car result)])
                (if (and (null? (segment-tail current-segment))
                         (fold-left (lambda (acc seg) (and acc (null? (segment-tail seg)))) #t (cdr result)))
                  (begin
                    (segment-tail-set! current-segment current-rule)
                    result)
                  (raise "wrong rule"))))
            (cons (make-segment current-rule '()) result)))
        '()
        rule-list))))

(define private:segment-cache-cell (make-thread-parameter #f))

(define (private:segment-cache)
  (let ([cell (private:segment-cache-cell)])
    (if (and (pair? cell) (eqv? (car cell) (get-thread-id)))
      (cdr cell)
      (let ([fresh (cons (get-thread-id) (make-weak-eq-hashtable))])
        (private:segment-cache-cell fresh)
        (cdr fresh)))))

(define (private-segment rule-list)
  (let ([cache (private:segment-cache)])
    (or (hashtable-ref cache rule-list #f)
      (let ([result (private:compute-segment rule-list)])
        (hashtable-set! cache rule-list result)
        result))))
)
