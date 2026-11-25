(library (scheme-langserver analysis document-checker type-mismatches)
  (export check-type-mismatches)
  (import
    (chezscheme)
    (only (srfi :13 strings) string-trim)

    (scheme-langserver virtual-file-system document)
    (scheme-langserver virtual-file-system index-node)

    (scheme-langserver analysis identifier reference)
    (scheme-langserver analysis identifier util)

    (scheme-langserver analysis type domain-specific-language inner-type-checker)
    (scheme-langserver analysis type domain-specific-language interpreter)
    (scheme-langserver analysis type substitutions generator)
    (scheme-langserver analysis type semantic-subtyping semtype))

(define PRIVATE-MAX-CHECK-MS-PER-DOCUMENT 10)
(define PRIVATE-MAX-RESULTS 64)
(define PRIVATE-MAX-CARTESIAN-PRODUCT 5000)
(define PRIVATE-MAX-FUEL 20000)

(define (private:now-ms)
  (let ([time (current-time)])
    (+ (* 1000 (time-second time)) (div (time-nanosecond time) 1000000))))

(define (private:type->string type)
  (string-trim (inner:type->string type)))

(define (private:split-parameters items)
  (let loop ([rest items] [fixed '()])
    (cond
      [(null? rest) (values (reverse fixed) #f #f #t)]
      [(or (eq? (car rest) '...) (eq? (car rest) '**1))
        (if (or (null? fixed) (not (null? (cdr rest))))
          (values #f #f #f #f)
          (let ([prefix (reverse (cdr fixed))]
              [repeated (car fixed)])
            (values prefix repeated (car rest) #t)))]
      [else (loop (cdr rest) (cons (car rest) fixed))])))

(define (private:position-status actuals expected)
  (let ([expected-sem (sem:convert expected)])
    (if (or (not expected-sem) (null? actuals))
      'unknown
      (let loop ([rest actuals] [saw-unknown? #f])
        (if (null? rest)
          (if saw-unknown? 'unknown 'mismatch)
          (let ([actual-sem (sem:convert (car rest))])
            (cond
              [(not actual-sem) (loop (cdr rest) #t)]
              [(sem:is-empty? (sem:intersect actual-sem expected-sem))
                (loop (cdr rest) saw-unknown?)]
              [else 'compatible])))))))

(define (private:parameter-for-index prefix repeated marker index)
  (if (< index (length prefix))
    (list-ref prefix index)
    repeated))

(define (private:check-arrow arrow actual-types)
  (if (not (inner:lambda? arrow))
    (if (sem:convert arrow) '(arity-mismatch) '(unknown))
    (let ([parameters (inner:lambda-param arrow)])
      (if (not (inner:list? parameters))
        '(unknown)
        (call-with-values
          (lambda () (private:split-parameters (inner:list-content parameters)))
          (lambda (prefix repeated marker valid?)
            (if (not valid?)
              '(unknown)
              (let* ([argument-count (length actual-types)]
                    [minimum
                      (+ (length prefix)
                        (cond
                          [(not marker) (if repeated 1 0)]
                          [(eq? marker '**1) 1]
                          [else 0]))]
                    [arity-ok?
                      (and (>= argument-count minimum)
                        (or marker
                          (and repeated (= argument-count (+ (length prefix) 1)))
                          (and (not repeated) (= argument-count (length prefix)))))])
                (if (not arity-ok?)
                  '(arity-mismatch)
                  (let loop ([index 0] [rest actual-types])
                    (if (null? rest)
                      '(compatible-or-unknown)
                      (let* ([expected
                               (private:parameter-for-index prefix repeated marker index)]
                            [status
                              (if expected
                                (private:position-status (car rest) expected)
                                'unknown)])
                        (cond
                          [(eq? status 'mismatch)
                            (list 'incompatible index expected (car rest))]
                          [else (loop (+ index 1) (cdr rest))])))))))))))))

(define (private:report-mismatch! document node outcomes)
  (let* ([detail
           (find (lambda (outcome) (eq? 'incompatible (car outcome))) outcomes)]
        [target
          (if detail
            (list-ref (cdr (index-node-children node)) (cadr detail))
            node)]
        [message
          (if detail
            (string-append
              "Type mismatch: no inferred signature accepts these arguments; expected "
              (private:type->string (caddr detail))
              ", got "
              (private:type->string (car (cadddr detail))))
            "Type mismatch: no inferred signature accepts these arguments")])
    (append-new-diagnoses document
      `(,(index-node-start target) ,(index-node-end target) 2
        ,message "type" "type-mismatch"))))

(define (private:interpret-cached node environment cache)
  (let ([cached (hashtable-ref cache node #f)])
    (if cached
      cached
      (let ([result (type:interpret-result-list node environment)])
        (unless (type:resource-context-degraded?
                  (type:environment-resource-context environment))
          (hashtable-set! cache node result))
        result))))

(define (private:possible-procedure-expression? expression)
  (cond
    [(index-node? expression) #t]
    [(identifier-reference? expression)
      (pair? (identifier-reference-type-expressions expression))]
    [(pair? expression) #t]
    [else #f]))

(define (private:check-outcomes document node head-types actual-types deadline)
  (let ([outcomes
          (map
            (lambda (arrow)
              (if (>= (private:now-ms) deadline)
                '(unknown)
                (private:check-arrow arrow actual-types)))
            head-types)])
    (when (and (pair? outcomes)
        (find (lambda (outcome) (eq? 'incompatible (car outcome))) outcomes)
        (not (find (lambda (outcome) (eq? 'compatible-or-unknown (car outcome))) outcomes))
        (not (find (lambda (outcome) (eq? 'unknown (car outcome))) outcomes)))
      (private:report-mismatch! document node outcomes))))

(define (private:check-application document node deadline cache)
  (let ([children (index-node-children node)])
    (when (exists private:possible-procedure-expression?
            (index-node-substitution-list (car children)))
      (let* ([context
               (make-type:resource-context
                 8 PRIVATE-MAX-RESULTS PRIVATE-MAX-CARTESIAN-PRODUCT
                 deadline PRIVATE-MAX-FUEL)]
            [environment (make-type:environment '() context)]
            [head-types (private:interpret-cached (car children) environment cache)])
        (unless (or (type:resource-context-degraded? context)
                  (not (find inner:lambda? head-types)))
          (let ([actual-types
                  (map
                    (lambda (argument)
                      (private:interpret-cached argument environment cache))
                    (cdr children))])
            (unless (type:resource-context-degraded? context)
              (private:check-outcomes document node head-types actual-types deadline))))))))

(define (private:application-node? node)
  (and (pair? (index-node-children node))
    (not (index-node-quote? node))
    (not (index-node-quasiquote? node))
    (not (index-node-syntax? node))
    (not (index-node-quasisyntax? node))))

(define (check-type-mismatches document)
  (document-diagnoses-set! document
    (filter
      (lambda (diagnosis)
        (not (and (>= (length diagnosis) 6)
          (string=? "type-mismatch" (list-ref diagnosis 5)))))
      (document-diagnoses document)))
  (when (type-inference-advanced?)
    (let ([deadline (+ (private:now-ms) PRIVATE-MAX-CHECK-MS-PER-DOCUMENT)]
        [visited (make-eq-hashtable)]
        [cache (make-eq-hashtable)])
      (let walk ([nodes (document-index-node-list document)] [continuations '()])
        (cond
          [(>= (private:now-ms) deadline) (void)]
          [(null? nodes)
            (unless (null? continuations)
              (walk (car continuations) (cdr continuations)))]
          [else
            (let ([node (dereference-index-node (car nodes))])
              (if (hashtable-ref visited node #f)
                (walk (cdr nodes) continuations)
                (begin
                  (hashtable-set! visited node #t)
                  (when (private:application-node? node)
                    (guard (exception [else (void)])
                      (private:check-application document node deadline cache)))
                  (walk (index-node-children node)
                    (cons (cdr nodes) continuations)))))])))))
)
