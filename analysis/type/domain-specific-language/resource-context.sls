(library (scheme-langserver analysis type domain-specific-language resource-context)
  (export
    make-type:resource-context
    type:default-max-results
    type:default-max-allocated-bytes
    type:resource-context-fuel
    type:resource-context-steps
    type:resource-context-cartesian-products
    type:resource-context-max-cartesian-product
    type:resource-context-max-allocated-bytes
    type:resource-context-allocated-bytes
    type:resource-context-degradations
    type:resource-context-degraded?
    type:consume-fuel!

    make-type:environment
    type:environment-substitution-list
    type:environment-result-list
    type:environment-result-list-set!
    type:environment-resource-context
    type:environment-preserve-bottom?
    type:environment-max-depth
    type:truncate-environment-results!

    type:new-result-buffer
    type:result-buffer-full?
    type:result-buffer-add!
    type:result-buffer-add-all!
    type:result-buffer-items
    type:collect-stream-results
    type:make-cartesian-product-stream)
  (import
    (chezscheme)

    (scheme-langserver util cartesian-product)
    (scheme-langserver util time))

(define PRIVATE-MAX-DEPTH 10)
(define PRIVATE-MAX-CARTESIAN-PRODUCT 50000)
(define PRIVATE-MAX-RESULTS 500)
(define PRIVATE-MAX-FUEL 200000)
(define PRIVATE-RESOURCE-CHECK-INTERVAL 32)

(define type:default-max-results (make-thread-parameter PRIVATE-MAX-RESULTS))
(define type:default-max-allocated-bytes (make-thread-parameter #f))

;; Deadline is an absolute millisecond timestamp measured with current-time.
;; A #f fuel disables only the step limit. Allocation is process-wide in Chez,
;; so the optional byte budget is a conservative soft limit, not an RSS cap.
(define-record-type type:resource-context
  (fields
    (immutable max-depth)
    (immutable max-results)
    (immutable max-cartesian-product)
    (immutable max-allocated-bytes)
    (immutable allocation-start)
    (immutable deadline)
    (mutable fuel)
    (mutable steps)
    (mutable cartesian-products)
    (mutable degradations))
  (protocol
    (lambda (new)
      (let ([check-argument!
              (lambda (key predicate? value)
                (unless (predicate? value)
                  (assertion-violation
                    'make-type:resource-context "invalid resource argument" (cons key value))))])
        (case-lambda
          [()
            (new PRIVATE-MAX-DEPTH (type:default-max-results) PRIVATE-MAX-CARTESIAN-PRODUCT
              (type:default-max-allocated-bytes) (bytes-allocated)
              #f PRIVATE-MAX-FUEL 0 0 '())]
          [(deadline)
            (check-argument! 'deadline
              (lambda (value) (or (not value) (and (real? value) (>= value 0)))) deadline)
            (new PRIVATE-MAX-DEPTH (type:default-max-results) PRIVATE-MAX-CARTESIAN-PRODUCT
              (type:default-max-allocated-bytes) (bytes-allocated)
              deadline PRIVATE-MAX-FUEL 0 0 '())]
          [(max-depth max-results max-cartesian-product deadline fuel)
            (check-argument! 'max-depth
              (lambda (value) (and (integer? value) (>= value 0))) max-depth)
            (check-argument! 'max-results
              (lambda (value) (and (integer? value) (> value 0))) max-results)
            (check-argument! 'max-cartesian-product
              (lambda (value) (and (integer? value) (> value 0))) max-cartesian-product)
            (check-argument! 'deadline
              (lambda (value) (or (not value) (and (real? value) (>= value 0)))) deadline)
            (check-argument! 'fuel
              (lambda (value) (or (not value) (and (integer? value) (>= value 0)))) fuel)
            (new max-depth max-results max-cartesian-product
              (type:default-max-allocated-bytes) (bytes-allocated)
              deadline fuel 0 0 '())]
          [(max-depth max-results max-cartesian-product deadline fuel max-allocated-bytes)
            (check-argument! 'max-depth
              (lambda (value) (and (integer? value) (>= value 0))) max-depth)
            (check-argument! 'max-results
              (lambda (value) (and (integer? value) (> value 0))) max-results)
            (check-argument! 'max-cartesian-product
              (lambda (value) (and (integer? value) (> value 0))) max-cartesian-product)
            (check-argument! 'deadline
              (lambda (value) (or (not value) (and (real? value) (>= value 0)))) deadline)
            (check-argument! 'fuel
              (lambda (value) (or (not value) (and (integer? value) (>= value 0)))) fuel)
            (check-argument! 'max-allocated-bytes
              (lambda (value) (or (not value) (and (integer? value) (>= value 0))))
              max-allocated-bytes)
            (new max-depth max-results max-cartesian-product max-allocated-bytes
              (bytes-allocated) deadline fuel 0 0 '())])))))

(define (type:resource-context-degraded? context)
  (not (null? (type:resource-context-degradations context))))

(define-record-type type:environment
  (fields
    (mutable substitution-list)
    (mutable result-list)
    (immutable resource-context)
    (immutable preserve-bottom?))
  (protocol
    (lambda (new)
      (case-lambda
        [(substitution-list)
          (new substitution-list '() (make-type:resource-context) #f)]
        [(substitution-list resource-context)
          (new substitution-list '() resource-context #f)]
        [(substitution-list resource-context preserve-bottom?)
          (new substitution-list '() resource-context preserve-bottom?)]))))

(define (private:note-degradation! context reason)
  (unless (memq reason (type:resource-context-degradations context))
    (type:resource-context-degradations-set!
      context
      (cons reason (type:resource-context-degradations context)))))

(define (type:resource-context-allocated-bytes context)
  (max 0
    (- (bytes-allocated)
      (type:resource-context-allocation-start context))))

(define (private:allocation-limit-reached! context)
  (let ([limit (type:resource-context-max-allocated-bytes context)])
    (and limit
      (>= (type:resource-context-allocated-bytes context) limit)
      (begin
        (private:note-degradation! context 'max-allocated-bytes)
        #t))))

(define (type:consume-fuel! environment)
  (let* ([context (type:environment-resource-context environment)]
      [fuel (type:resource-context-fuel context)]
      [steps (type:resource-context-steps context)]
      [deadline (type:resource-context-deadline context)]
      [allocation-limit-reached?
        (and (zero? (modulo steps PRIVATE-RESOURCE-CHECK-INTERVAL))
          (private:allocation-limit-reached! context))])
    (cond
      [(and fuel (<= fuel 0))
        (unless (or (memq 'deadline (type:resource-context-degradations context))
                  (memq 'max-allocated-bytes (type:resource-context-degradations context)))
          (private:note-degradation! context 'fuel))
        #f]
      [allocation-limit-reached?
        (type:resource-context-fuel-set! context 0)
        #f]
      [(and deadline
          (zero? (modulo steps PRIVATE-RESOURCE-CHECK-INTERVAL))
          (>= (current-time-ms) deadline))
        (private:note-degradation! context 'deadline)
        (type:resource-context-fuel-set! context 0)
        #f]
      [else
        (type:resource-context-steps-set! context (+ steps 1))
        (when fuel
          (type:resource-context-fuel-set! context (- fuel 1))
          (when (zero? (type:resource-context-fuel context))
            (private:note-degradation! context 'fuel)))
        #t])))

(define (type:environment-max-depth environment)
  (type:resource-context-max-depth (type:environment-resource-context environment)))

(define (type:truncate-environment-results! environment)
  (let* ([result-list (type:environment-result-list environment)]
      [context (type:environment-resource-context environment)]
      [max-results (type:resource-context-max-results context)])
    (when (> (length result-list) max-results)
      (private:note-degradation! context 'max-results)
      (type:environment-result-list-set! environment (list-head result-list max-results)))))

(define-record-type private:result-buffer
  (fields
    (immutable context)
    (immutable seen)
    (mutable reversed-items)
    (mutable count)))

(define (type:new-result-buffer environment)
  (make-private:result-buffer
    (type:environment-resource-context environment)
    (make-hashtable equal-hash equal?)
    '()
    0))

(define (type:result-buffer-full? buffer)
  (>= (private:result-buffer-count buffer)
    (type:resource-context-max-results (private:result-buffer-context buffer))))

(define (type:result-buffer-add! buffer item)
  (let ([seen (private:result-buffer-seen buffer)]
      [context (private:result-buffer-context buffer)])
    (cond
      [(hashtable-contains? seen item) #t]
      [(type:result-buffer-full? buffer)
        (private:note-degradation! context 'max-results)
        #f]
      [else
        (hashtable-set! seen item #t)
        (private:result-buffer-reversed-items-set!
          buffer
          (cons item (private:result-buffer-reversed-items buffer)))
        (private:result-buffer-count-set! buffer (+ (private:result-buffer-count buffer) 1))
        (when (type:result-buffer-full? buffer)
          (private:note-degradation! context 'max-results))
        #t])))

(define (type:result-buffer-add-all! buffer items)
  (let loop ([rest items])
    (cond
      [(null? rest) #t]
      [(or (not (pair? rest)) (type:result-buffer-full? buffer)) #f]
      [(type:result-buffer-add! buffer (car rest)) (loop (cdr rest))]
      [else #f])))

(define (type:result-buffer-items buffer)
  (reverse (private:result-buffer-reversed-items buffer)))

(define (type:collect-stream-results environment stream process)
  (let ([buffer (type:new-result-buffer environment)])
    (fold-stream stream buffer
      (lambda (current-buffer combination)
        (type:result-buffer-add-all! current-buffer (process combination))
        (values current-buffer (not (type:result-buffer-full? current-buffer)))))
    (type:result-buffer-items buffer)))

(define (type:make-cartesian-product-stream environment selected)
  (let* ([context (type:environment-resource-context environment)]
      [emitted 0])
    (if (not selected)
      (lambda () #f)
      (make-cartesian-product-stream selected
        (lambda ()
          (cond
            [(>= emitted (type:resource-context-max-cartesian-product context))
              (private:note-degradation! context 'max-cartesian-product)
              #f]
            [else (type:consume-fuel! environment)]))
        (lambda (_)
          (set! emitted (+ emitted 1))
          (type:resource-context-cartesian-products-set!
            context
            (+ (type:resource-context-cartesian-products context) 1)))))))
)
