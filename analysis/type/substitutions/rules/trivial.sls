(library (scheme-langserver analysis type substitutions rules trivial)
  (export 
    trivial-process
    generate-symbols-with 
    index-of)
  (import 
    (chezscheme) 

    (scheme-langserver util contain)

    (scheme-langserver analysis identifier reference)
    (scheme-langserver analysis identifier meta)

    (scheme-langserver virtual-file-system index-node)
    (scheme-langserver virtual-file-system document))
(define (private:resolve-pointer-reference document pointer-reference)
  (let ([identifier (identifier-reference-identifier pointer-reference)])
    (let ([candidates
           (append
             (document-ordered-reference-list document)
             (apply append
               (map
                 (lambda (node)
                   (let ([expression (annotation-stripped (index-node-datum/annotations node))])
                     (if (and (pair? expression) (eq? 'library (car expression)))
                       (index-node-references-import-in-this-node node)
                       '())))
                 (document-index-node-list document))))])
      (let ([matches
             (filter
               (lambda (r)
                 (and (eq? identifier (identifier-reference-identifier r))
                      (not (eq? 'pointer (identifier-reference-type r)))
                      (or (not (null? (identifier-reference-type-expressions r)))
                          (not (null? (identifier-reference-index-node r))))))
               candidates)])
        (if (null? matches)
          '()
          (car matches))))))


(define private-char? (construct-type-expression-with-meta 'char?))
(define private-string? (construct-type-expression-with-meta 'string?))
(define private-boolean? (construct-type-expression-with-meta 'boolean?))
(define private-fixnum? (construct-type-expression-with-meta 'fixnum?))
(define private-bignum? (construct-type-expression-with-meta 'bignum?))
(define private-integer? (construct-type-expression-with-meta 'integer?))
(define private-cflonum? (construct-type-expression-with-meta 'cflonum?))
(define private-flonum? (construct-type-expression-with-meta 'flonum?))
(define private-rational? (construct-type-expression-with-meta 'rational?))
(define private-real? (construct-type-expression-with-meta 'real?))
(define private-complex? (construct-type-expression-with-meta 'complex?))
(define private-number? (construct-type-expression-with-meta 'number?))
(define private-symbol? (construct-type-expression-with-meta 'symbol?))

(define trivial-process 
  (case-lambda 
    [(document index-node) 
      (let ([target (index-node-shared-reference index-node)])
        (cond
          [target
            (extend-index-node-substitution-list index-node target)]
          [(vector? (index-node-expression index-node))
            (trivial-process document index-node (index-node-expression index-node) #f #t)]
          [(null? (index-node-children index-node))
            (let* ([ann (index-node-datum/annotations index-node)]
                [expression (annotation-stripped ann)])
              (trivial-process document index-node expression #f #f))]
          [else '()]))]
    [(document index-node expression allow-unquote? quoted?)
      (trivial-process document index-node expression allow-unquote? quoted? (make-eq-hashtable))]
    [(document index-node expression allow-unquote? quoted? visited)
      (cond
        ;These clauses won't be affected by quote
        [(char? expression) (extend-index-node-substitution-list index-node private-char?)]
        [(string? expression) (extend-index-node-substitution-list index-node private-string?)]
        [(boolean? expression) (extend-index-node-substitution-list index-node private-boolean?)]
        [(fixnum? expression) (extend-index-node-substitution-list index-node private-fixnum?)]
        [(bignum? expression) (extend-index-node-substitution-list index-node private-bignum?)]
        [(integer? expression) (extend-index-node-substitution-list index-node private-integer?)]
        [(cflonum? expression) (extend-index-node-substitution-list index-node private-cflonum?)]
        [(flonum? expression) (extend-index-node-substitution-list index-node private-flonum?)]
        [(rational? expression) (extend-index-node-substitution-list index-node private-rational?)]
        [(real? expression) (extend-index-node-substitution-list index-node private-real?)]
        [(complex? expression) (extend-index-node-substitution-list index-node private-complex?)]
        [(number? expression) (extend-index-node-substitution-list index-node private-number?)]

        [(and (symbol? expression) (not quoted?))
          (for-each 
            (lambda (identifier-reference) 
              (private-process document identifier-reference index-node))
            (find-available-references-for document index-node expression))]
        [(symbol? expression) (extend-index-node-substitution-list index-node private-symbol?)]

        ;Identity-based sharing cuts cycles without traversing equal? graphs.
        [(and (or (pair? expression) (vector? expression))
            (hashtable-ref visited expression #f))
          => (lambda (target)
            (extend-index-node-substitution-list index-node target))]
        [(and (pair? expression) (not (list? expression)))
          (let* ([f (car expression)]
              [l (cdr expression)]
              [_ (hashtable-set! visited expression index-node)]
              [new-index-node-f (make-virtual-index-node index-node)]
              [new-index-node-l (make-virtual-index-node index-node)])
            (extend-index-node-substitution-list
              index-node
              `(inner:pair? ,new-index-node-f ,new-index-node-l))
            (trivial-process document new-index-node-f f allow-unquote? quoted? visited)
            (trivial-process document new-index-node-l l allow-unquote? quoted? visited))]
        [(or (list? expression) (vector? expression))
          (let* ([is-list? (list? expression)]
              [_ (hashtable-set! visited expression index-node)]
              [middle-result
                (map
                  (lambda (current-expression)
                    (let ([v (make-virtual-index-node index-node)])
                      (if (and (private-unquote-splicing? index-node document current-expression) allow-unquote? quoted?)
                        (trivial-process document v current-expression #f #t visited)
                        (trivial-process document v current-expression allow-unquote? quoted? visited))
                      v))
                  (if is-list? expression (vector->list expression)))]
              [final-result `(,(if is-list? 'inner:list? 'inner:vector?) ,@middle-result)])
            (extend-index-node-substitution-list index-node final-result))]
        [else '()])]))

(define (private-process document identifier-reference index-node)
  ; Resolve 'pointer placeholders created by export-process for libraries that
  ; use include/resolve (e.g. SRFIs). The real definition is stored in the
  ; library index-node's references-import-in-this-node after include/resolve
  ; has run. Cache the result in identifier-reference-parents.
  (when (and (eq? 'pointer (identifier-reference-type identifier-reference))
             (null? (identifier-reference-parents identifier-reference)))
    (let ([resolved (private:resolve-pointer-reference
                      (identifier-reference-document identifier-reference)
                      identifier-reference)])
      (unless (null? resolved)
        (identifier-reference-parents-set! identifier-reference `(,resolved)))))
  (if (null? (identifier-reference-parents identifier-reference))
    (let* ([target-document (identifier-reference-document identifier-reference)]
        [target-index-node (identifier-reference-index-node identifier-reference)]
        [type-expressions (identifier-reference-type-expressions identifier-reference)]
        [type (identifier-reference-type identifier-reference)])
      (cond 
        [(and (contain? '(constructor getter setter ) type) (not (null? target-index-node)))
          (extend-index-node-substitution-list index-node identifier-reference)]
        [(and (equal? 'predicator type) (not (null? target-index-node)))
          (extend-index-node-substitution-list index-node `(,private-boolean? <- (inner:list? something?)))]
        ;it's in r6rs library or imported from another file
        [(null? target-index-node)
          (if (null? type-expressions)
            ;; When type-expressions are empty (e.g. predicator after record.sls
            ;; stopped setting them), fall back to type-specific defaults so that
            ;; imported identifiers still get useful hover information.
            (if (equal? 'predicator type)
              (extend-index-node-substitution-list index-node `(,private-boolean? <- (inner:list? something?)))
              '())
            (for-each 
              (lambda (t) (extend-index-node-substitution-list index-node t))
              type-expressions))]
        ; this can't be excluded by identifier-catching rules
        [(equal? index-node target-index-node) '()]
        ;local
        ;You can't cache and speed up this clause by distinguishing variable in/not in 
        ;identifier-reference-initialization-index-node scope, because reify depdends on 
        ;implicit conversion and there may be several nested variable initializations for
        ;which we can't cleanly decide when to do the imlicit conversion.
        [(equal? document target-document)
          (extend-index-node-substitution-list index-node target-index-node)
            ; `((,variable = ,(index-node-variable target-index-node)))
            ;implicit conversion for gradual typing
          (cond 
            [(null? (index-node-parent index-node)) '()]
            [(and 
                (is-ancestor? (identifier-reference-initialization-index-node identifier-reference) index-node) 
                (is-first-child? index-node) 
                (equal? 'parameter (identifier-reference-type identifier-reference)))
              (let* ([ancestor (index-node-parent index-node)]
                  [children (index-node-children ancestor)]
                  [rests (cdr children)])
                (extend-index-node-substitution-list target-index-node `(,ancestor <- (inner:list? ,@rests))))]
            [(and 
                (is-ancestor? (identifier-reference-initialization-index-node identifier-reference) index-node) 
                (equal? 'parameter (identifier-reference-type identifier-reference)))
              (let* ([ancestor (index-node-parent index-node)]
                  [children (index-node-children ancestor)]
                  [head (car children)]
                  [rests (cdr children)]
                  [index (index-of rests index-node)]
                  [symbols (generate-symbols-with "d" (length rests))])
                (if (= index (length rests))
                  '()
                  (extend-index-node-substitution-list
                    target-index-node
                    `((with ((a b c)) 
                      ((with ((x ,@symbols))
                        ,(vector-ref (list->vector symbols) index))
                        c)) 
                      ,head))))]
            [else '()])]
        ;import
        [else 
          (if (null? type-expressions)
            (map 
              (lambda (ancestor)
                (extend-index-node-substitution-list index-node (identifier-reference-index-node ancestor)))
              (root-ancestor identifier-reference))
            (for-each 
              (lambda (t) (extend-index-node-substitution-list index-node t))
              type-expressions))]))
    (for-each 
      (lambda (parent) (private-process document parent index-node))
      (identifier-reference-parents identifier-reference))))

(define (generate-symbols-with base-string max)
  (let loop ([result '()])
    (if (< (length result) max)
      (loop `(,@result ,(string->symbol (string-append base-string (number->string (length result))))))
      result)))

(define (index-of target-list target-index-node)
  (let loop ([i 0] [lst target-list])
    (cond 
      [(null? lst) i]
      [(equal? (car lst) target-index-node) i]
      [else (loop (+ i 1) (cdr lst))])))

(define (private-unquote-splicing? index-node document current-expression)
  (if (pair? current-expression)
    (if (equal? unquote-splicing? (car current-expression))
      (meta-for? index-node document 'unquote-splicing)
      #f)
    #f))
)
