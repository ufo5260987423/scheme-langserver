(library (scheme-langserver analysis type domain-specific-language interpreter)
  (export 
    type:interpret
    type:interpret-result-list
    type:environment-result-list
    type:solved?
    type:partially-solved?
    type:depature&interpret->result-list
    type:recursive-interpret-result-list

    type:interpret->strings

    type:->?
    type:<-?
    type:=?

    make-type:environment
    type:environment-resource-context
    type:environment-preserve-bottom?
    make-type:resource-context
    type:default-max-results
    type:default-max-allocated-bytes
    type:resource-context-fuel
    type:resource-context-steps
    type:resource-context-cartesian-products
    type:resource-context-max-allocated-bytes
    type:resource-context-allocated-bytes
    type:resource-context-degradations
    type:resource-context-degraded?

    execute-macro
    macro-head-execute-with
    private-with)
  (import 
    (chezscheme)
    (ufo-match)

    (scheme-langserver virtual-file-system index-node)

    (scheme-langserver util contain)
    (scheme-langserver util dedupe)
    (ufo-try)

    (scheme-langserver analysis identifier reference)

    (scheme-langserver analysis type domain-specific-language resource-context)
    (scheme-langserver analysis type semantic-subtyping semtype)
    (scheme-langserver analysis type domain-specific-language inner-type-checker)
    (scheme-langserver analysis type domain-specific-language syntax-candy))

(define PRIVATE-MAX-RECURSION 2)
(define PRIVATE-MAX-RECURSION-SET-SIZE 400)

(define-record-type private:cycle-residue
  (fields expression))

; Only cycles through a type constructor can represent recursive types.
(define (private:productive-cycle? memory expression)
  (let loop ([rest memory])
    (and (pair? rest)
      (if (equal? (car rest) expression)
        (find
          (lambda (item)
            (and (list? item)
              (or
                (inner:list? item)
                (inner:pair? item)
                (inner:vector? item)
                (inner:lambda? item))))
          (cdr rest))
        (loop (cdr rest))))))

(define (type:interpret->strings target)
  (map inner:type->string (type:interpret-result-list (private-substitute-index-node&macro target))))

(define (private-substitute-index-node&macro target)
  (cond 
    [(inner:macro? target) 'something?]
    [(private:cycle-residue? target) 'something?]
    [(index-node? target) 'something?]
    [(null? target) target]
    [(symbol? target) target]
    [(inner:lambda? target) (map private-substitute-index-node&macro target)]
    [(list? target) 
      (let ([tmp (map private-substitute-index-node&macro target)])
        (if (equal? 'something? (car tmp))
          'something?
          tmp))]
    [(and (list? target) (equal? 'something? (car target))) 'something?]
    [else target]))
;;;;;;;;;;;;;;;;;;;;;;;;;;type equity;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define type:->?
  (case-lambda
    [(left right) (type:->? left right (make-type:environment '()))]
    [(left right env) (type:->? left right env (type:environment-max-depth env))]
    [(left right env max-depth) 
      (cond
        [(equal? left right) #t]
        [(equal? left 'something?) #f]
        [(equal? right 'something?) #t]
        ;route-4 switch: set-theoretic judgment when both sides convert.
        ;Undetermined sides (index-nodes, templates with unresolved
        ;components) fall through to the legacy structural paths below.
        [(and (sem:convert left) (sem:convert right))
          (sem:subtype? (sem:convert left) (sem:convert right))]
        [(and (identifier-reference? left) (identifier-reference? right)) 
          (and (not (null? (identifier-reference-parents right)))
            (or (contain? (identifier-reference-parents right) left)
              (fold-left
                (lambda (l r)
                  (if l
                    (type:->? left r env max-depth)
                    #f))
                #t
                (identifier-reference-parents right))))]
        ; [(and (inner:lambda? left) (inner:lambda? right)) ]
        [(and (list? left) (list? right))
          (let* ([processed-left (inner:?->pair left)]
              [processed-right (inner:?->pair right)]
              [pairs (candy:match-left-if-possible processed-left processed-right)])
            (if pairs
              (fold-left
                (lambda (l pair)
                  (if l
                    (type:->? (car pair) (cdr pair) env max-depth)
                    #f))
                #t
                pairs)
              #f))]
        [else  (contain? (type:interpret-result-list left env '() max-depth) right)])]))

(define type:<-?
  (case-lambda
    [(left right env) (type:->? right left env (type:environment-max-depth env))]
    [(left right env max-depth) (type:->? right left env max-depth)]))

(define type:=?
  (case-lambda
    [(left right env)
      (and
        (type:->? left right env (type:environment-max-depth env))
        (type:<-? left right env (type:environment-max-depth env)))]
    [(left right env max-depth) (and (type:->? left right env max-depth) (type:<-? left right env max-depth))]))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (private:drop-cycle-residues results)
  (let ([concrete
          (filter
            (lambda (candidate)
              (not (private:cycle-residue? candidate)))
            results)])
    (if (pair? concrete) concrete results)))

(define (private:replace-cycle-residues expression)
  (cond
    [(private:cycle-residue? expression) 'something?]
    [(list? expression) (map private:replace-cycle-residues expression)]
    [else expression]))

(define (private:normalize-bottom-candidates results)
  (let ([remaining
          (filter (lambda (candidate) (not (eq? 'nothing? candidate))) results)])
    (if (and (null? remaining) (pair? results))
      '(nothing?)
      remaining)))

(define type:interpret-result-list
  (case-lambda 
    [(expression) (type:environment-result-list (type:interpret expression))]
    [(expression env) (type:environment-result-list (type:interpret expression env))]
    [(expression env memory) (type:environment-result-list (type:interpret expression env memory))]
    [(expression env memory max-depth) (type:environment-result-list (type:interpret expression env memory max-depth))]))

(define (type:solved? expression)
  (cond
    [(index-node? expression) #f]
    [(private:cycle-residue? expression) #f]
    [(inner:macro? expression) #f]
    [(inner:executable? expression) #f]
    [(list? expression)
      (if (not (inner:trivial? expression))
        #f
        (fold-left 
          (lambda (r l)
            (and r (type:solved? l)))
          #t
          expression))]
    [else #t]))

(define type:partially-solved? 
  (case-lambda 
    [(expression) (type:partially-solved? expression 1)]
    [(expression minium-solved-leaves) 
      (letrec ([get-leaves 
            (lambda (current-expression acc)
              (if (list? current-expression)
                (fold-left (lambda (a e) (get-leaves e a)) acc current-expression)
                (cons current-expression acc)))])
        (<= minium-solved-leaves (length (filter type:solved? (get-leaves expression '()))))) ]))

(define type:recursive-interpret-result-list
  (case-lambda 
    [(expression) (type:recursive-interpret-result-list expression (make-type:environment '()))]
    [(expression env) (type:recursive-interpret-result-list expression env (type:environment-max-depth env) PRIVATE-MAX-RECURSION PRIVATE-MAX-RECURSION-SET-SIZE)]
    [(expression env max-depth max-recursion max-recursion-set-size) 
      ; (debug:pretty-print-substitution (type:environment-substitution-list env))
      (let loop ([i 0]
          [target-expression-list `(,expression)]
          [env-iterator
            (make-type:environment
              (type:environment-substitution-list env)
              (type:environment-resource-context env)
              (type:environment-preserve-bottom? env))]
          [result '()])
        (if (or (<= max-recursion i) (<= max-recursion-set-size (length target-expression-list)))
          (dedupe-deduped result target-expression-list)
          (let* ([r0 
                (fold-left
                  dedupe-deduped
                  '()
                  (map
                    (lambda (e) (type:depature&interpret->result-list e env-iterator max-depth))
                    target-expression-list))]
              [r1 (filter type:solved? r0)])
            (loop 
              (+ 1 i)
              (filter (lambda (maybe) (not (type:solved? maybe))) r0)
              env-iterator
              (fold-left (lambda (acc item) (cons item acc)) result r1)))))]))

(define type:depature&interpret->result-list
  (case-lambda
    [(expression) (type:depature&interpret->result-list expression (make-type:environment '()))]
    [(expression env) (type:depature&interpret->result-list expression env (type:environment-max-depth env))]
    [(expression env max-depth)
      (cond
        [(inner:executable? expression) (type:interpret-result-list expression env '() max-depth)]
        [(and (list? expression) (inner:contain? expression inner:macro?))
          (type:collect-stream-results env
            (private:make-cartesian-product-stream env
              (map (lambda (item) (type:depature&interpret->result-list item env max-depth)) expression))
            (lambda (combination)
              (type:interpret-result-list combination env '() max-depth)))]
        [else (type:interpret-result-list expression env '() max-depth)])]))

(define type:interpret
  (case-lambda
    [(expression env memory max-depth)
      (type:environment-result-list-set! env '())
      (if (not (type:consume-fuel! env))
        (type:environment-result-list-set! env '(something?))
        (let ([new-memory `(,@memory ,expression)])
          (cond
            [(null? expression) expression]
            [(<= max-depth (length memory))
              (type:environment-result-list-set! env `(,expression))]
            [(contain? memory expression)
              (type:environment-result-list-set! env
                (if (or
                    (not (index-node? expression))
                    (private:productive-cycle? memory expression))
                  `(,expression)
                  `(,(make-private:cycle-residue expression))))]
            [(inner:executable? expression)
              ;the clause sequence is important
              (match expression
                [((? inner:macro? l) params ...)
                  (type:environment-result-list-set! env
                    (type:collect-stream-results env
                      (private:make-cartesian-product-stream env
                        (map
                          (lambda (item)
                            (type:interpret-result-list item env new-memory max-depth))
                          params))
                      (lambda (for-template)
                        ;avoid nested macros
                        (if (inner:contain? for-template inner:macro?)
                          (list expression)
                          (try
                            (type:interpret-result-list
                              (macro-head-execute-with expression for-template)
                              env new-memory max-depth)
                            (except c [else (list expression)]))))))]
                [((? inner:lambda? l) params ...)
                  (if (inner:list? (inner:lambda-param l))
                    (if (inner:contain? l index-node?)
                      (let ([pairs
                              (candy:match-left-if-possible
                                (inner:list-content (inner:lambda-param l)) params)])
                        (if pairs
                          (try
                            (type:environment-result-list-set! env
                              (type:interpret-result-list
                                (private-with (inner:lambda-return l) pairs)
                                env new-memory max-depth))
                            (except c (type:environment-result-list-set! env '())))
                          (type:environment-result-list-set! env '())))
                      ;Meta-level arrows have no parameter index-nodes. Their
                      ;arity/shape must match, but argument types are not checked.
                      (type:environment-result-list-set! env
                        (if (candy:matchable? (inner:list-content (inner:lambda-param l)) params)
                          (list (inner:lambda-return l))
                          '())))
                    (type:environment-result-list-set! env (list (inner:lambda-return l))))]
                [else expression])]
            [(index-node? expression)
              (let ([tmp (index-node-substitution-list expression)]
                  [buffer (type:new-result-buffer env)])
                (if (null? tmp)
                  (type:result-buffer-add! buffer expression)
                  (let loop ([rest tmp])
                    (when (and (pair? rest) (not (type:result-buffer-full? buffer)))
                      (let ([reified (car rest)])
                        (if (equal? reified expression)
                          (type:result-buffer-add! buffer reified)
                          (type:result-buffer-add-all! buffer
                            (type:interpret-result-list reified env new-memory max-depth)))
                        (loop (cdr rest))))))
                (type:environment-result-list-set! env (type:result-buffer-items buffer)))]
            [(inner:macro? expression)
              (type:environment-result-list-set! env `(,expression))]
            [(inner:lambda? expression)
              (let* ([return-results
                      (type:interpret-result-list
                        (inner:lambda-return expression) env new-memory max-depth)]
                  [param-results
                    (type:interpret-result-list
                      (inner:lambda-param expression) env new-memory max-depth)])
                (type:environment-result-list-set! env
                  (type:collect-stream-results env
                    (private:make-cartesian-product-stream env
                      (list return-results param-results))
                    (lambda (combination)
                      (list `(,(car combination) <- ,(cadr combination)))))))]
            [(or (inner:list? expression) (inner:vector? expression) (inner:pair? expression))
              (type:environment-result-list-set! env
                (type:collect-stream-results env
                  (private:make-cartesian-product-stream env
                    (map
                      (lambda (item)
                        (type:interpret-result-list item env new-memory max-depth))
                      expression))
                  list))]
            ;A plain list can become executable after its head resolves to a
            ;lambda or macro. Failed macro residue needs the departure wrapper.
            [(and (list? expression) (not (inner:contain? expression inner:macro?)))
              (let ([filtered
                      (filter
                        (lambda (r) (or (inner:macro? r) (inner:lambda? r)))
                        (type:interpret-result-list (car expression) env new-memory max-depth))]
                    [buffer (type:new-result-buffer env)])
                (if (null? filtered)
                  (type:result-buffer-add! buffer expression)
                  (let loop ([rest filtered])
                    (when (and (pair? rest) (not (type:result-buffer-full? buffer)))
                      (type:result-buffer-add-all! buffer
                        (type:interpret-result-list
                          `(,(car rest) ,@(cdr expression)) env new-memory max-depth))
                      (loop (cdr rest)))))
                (type:environment-result-list-set! env (type:result-buffer-items buffer)))]
            [(identifier-reference? expression)
              (cond
                [(and (not (null? (identifier-reference-type-expressions expression)))
                    (contain? '(constructor getter setter) (identifier-reference-type expression)))
                  (let ([buffer (type:new-result-buffer env)])
                    (type:result-buffer-add-all!
                      buffer (identifier-reference-type-expressions expression))
                    (type:environment-result-list-set! env (type:result-buffer-items buffer)))]
                [else (type:environment-result-list-set! env `(,expression))])]
            [else (type:environment-result-list-set! env (list expression))])))
      (type:environment-result-list-set! env
        (let* ([results (dedupe (type:environment-result-list env))]
            [results (private:drop-cycle-residues results)]
            [results
              (if (null? memory)
                (private:replace-cycle-residues results)
                results)])
          (if (type:environment-preserve-bottom? env)
            results
            (private:normalize-bottom-candidates results))))
      (type:truncate-environment-results! env)
      env]
    [(expression env memory) (type:interpret expression env memory (type:environment-max-depth env))]
    [(expression env) (type:interpret expression env '())]
    [(expression) (type:interpret expression (make-type:environment '()) '())]))

(define (macro-head-execute-with expression interpreted-inputs)
  (match expression
    [(('with ((? inner:macro-template? denotions) **1) body) (? inner:trivial? inputs) **1) 
      (execute-macro `((with ,denotions ,body) ,@interpreted-inputs))]
    [else (raise 'macro-not-match:macro-head-execute-with)]))

(define (execute-macro expression)
  (match expression
    [(('with ((? inner:macro-template? denotions) **1) body) inputs ...)
      (let* ([expanded-inputs (map execute-macro inputs)]
          [pairs
            (and (andmap inner:trivial? expanded-inputs)
              (candy:match-left-if-possible denotions expanded-inputs))])
        (if pairs
          (execute-macro (private-with body pairs))
          expression))]
    ;only usable in with-macro
    [('with-append (? list? a) (? list? b)) (execute-macro (append a b))]
    ;only usable in with-macro
    [('with-equal? a b body) (if (equal? a b) (execute-macro body) expression)]
    [else expression]))

(define (private-with body match-pairs)
  (fold-left
    (lambda (left pair)
      (let ([denotion (car pair)]
          [input (cdr pair)])
        (cond 
          [(symbol? denotion) (private-substitute left denotion input)]
          [(index-node? denotion) (private-substitute left denotion input)]
          ; [(index-node? input) (private-substitute denotion left input)]
          ; [(identifier-reference? denotion) 
          ;   (if (type:<- denotion input env)
          ;     left
          ;     (riase 'macro-not-match))]
          [(identifier-reference? denotion) left]
          [(and (list? denotion) (list? input))
            (let ([pairs (candy:match-left-if-possible denotion input)])
              (if pairs
                (private-with body pairs)
                (raise 'macro-not-match:private-with-list?)))]
          [else (raise 'macro-not-match:private-with-else)])))
    body 
    match-pairs))

(define (private-substitute tree from to)
  (if (equal? tree from)
    to
    (if (list? tree)
      (map (lambda (item) (private-substitute item from to)) tree)
      tree)))

(define (private:cartesian-product-below-limit? dimensions limit)
  (if (exists null? dimensions)
    #t
    (let loop ([rest dimensions] [amount 1])
      (if (null? rest)
        (< amount limit)
        (let ([next (* amount (length (car rest)))])
          (and (< next limit)
            (loop (cdr rest) next)))))))

(define (private:select-cartesian-dimensions context target-list)
  (let ([max (type:resource-context-max-cartesian-product context)]
      [deduplicated-target-list (map dedupe target-list)])
    (let loop ([filters
                (list
                  (lambda (i) i)
                  (lambda (i) (filter type:partially-solved? i))
                  (lambda (i) (filter (lambda (r) (type:partially-solved? r 2)) i))
                  (lambda (i) (filter (lambda (r) (type:partially-solved? r 3)) i))
                  (lambda (i) (filter type:solved? i))
                  (lambda (_) '()))])
      (if (null? filters)
        #f
        (let ([filtered-result (map (car filters) deduplicated-target-list)])
          (if (private:cartesian-product-below-limit? filtered-result max)
            filtered-result
            (loop (cdr filters))))))))

(define (private:make-cartesian-product-stream environment target-list)
  (type:make-cartesian-product-stream environment
    (private:select-cartesian-dimensions
      (type:environment-resource-context environment) target-list)))
)