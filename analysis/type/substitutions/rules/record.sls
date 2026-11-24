(library (scheme-langserver analysis type substitutions rules record)
  (export define-record-type-process record-types-substitutions-for!)
  (import
    (chezscheme)
    (ufo-match-steer)

    (scheme-langserver virtual-file-system document)
    (scheme-langserver virtual-file-system index-node)

    (scheme-langserver analysis identifier reference)
    (scheme-langserver analysis identifier meta)
    (scheme-langserver analysis identifier util)

    (scheme-langserver util dedupe)
    (scheme-langserver util cartesian-product)

    (scheme-langserver analysis type domain-specific-language inner-type-checker)
    (scheme-langserver analysis type domain-specific-language interpreter))

(define PRIVATE-MAX-REFINEMENT-MS-PER-DOCUMENT 50)
(define PRIVATE-MAX-FIELD-CANDIDATES 8)
(define PRIVATE-MAX-CONSTRUCTOR-SIGNATURES 32)

(define-record-type private:field-descriptor
  (fields getter setter))
(define-record-type private:record-descriptor
  (fields document node predicator constructor parent fields protocol?))

(define (private:now-ms)
  (let ([time (current-time)])
    (+ (* 1000 (time-second time)) (div (time-nanosecond time) 1000000))))

(define (private:expression node)
  (annotation-stripped (index-node-datum/annotations node)))

(define (private:collect-identifiers node)
  (let walk ([nodes (list node)] [visited (make-eq-hashtable)] [result '()])
    (if (null? nodes)
      result
      (let ([current (dereference-index-node (car nodes))])
        (if (hashtable-ref visited current #f)
          (walk (cdr nodes) visited result)
          (begin
            (hashtable-set! visited current #t)
            (walk
              (append (index-node-children current) (cdr nodes))
              visited
              (append (index-node-references-export-to-other-node current) result))))))))

(define (private:find-reference type collection)
  (find (lambda (reference) (eq? type (identifier-reference-type reference))) collection))

(define (private:field-accessor type accessor-node collection)
  (find
    (lambda (reference)
      (and (eq? type (identifier-reference-type reference))
        (eq? accessor-node (identifier-reference-index-node reference))))
    collection))

(define (private:parse-field spec collection)
  (let* ([expression (private:expression spec)]
      [children (index-node-children spec)])
    (and (list? expression)
      (memq (car expression) '(mutable immutable))
      (pair? (cdr children))
      (let* ([name-node (cadr children)]
          [explicit-getter (and (>= (length children) 3) (caddr children))]
          [getter-node (or explicit-getter name-node)]
          [explicit-setter
            (and (eq? (car expression) 'mutable)
              (>= (length children) 4)
              (cadddr children))]
          [setter-node
            (and (eq? (car expression) 'mutable)
              (or explicit-setter name-node))]
          [getter (private:field-accessor 'getter getter-node collection)]
          [setter (and setter-node (private:field-accessor 'setter setter-node collection))])
        (and getter (make-private:field-descriptor getter setter))))))

(define (private:direct-fields node collection)
  (apply append
    (map
      (lambda (clause)
        (let ([expression (private:expression clause)])
          (if (and (list? expression)
                (not (null? expression))
                (eq? 'fields (car expression)))
            (filter
              (lambda (field) field)
              (map
                (lambda (spec) (private:parse-field spec collection))
                (cdr (index-node-children clause))))
            '())))
      (cddr (index-node-children node)))))

(define (private:parent-reference document node)
  (let ([clause
          (find
            (lambda (item)
              (let ([expression (private:expression item)])
                (and (list? expression)
                  (= (length expression) 2)
                  (eq? 'parent (car expression)))))
            (cddr (index-node-children node)))])
    (and clause
      (let* ([children (index-node-children clause)]
          [name-node (cadr children)]
          [name (private:expression name-node)])
        (find
          (lambda (reference) (eq? 'syntax (identifier-reference-type reference)))
          (find-available-references-for document name-node name))))))

(define (private:has-protocol? node)
  (find
    (lambda (item)
      (let ([expression (private:expression item)])
        (and (list? expression)
          (not (null? expression))
          (eq? 'protocol (car expression)))))
    (cddr (index-node-children node))))

(define private:parse-descriptor
  (case-lambda
    [(document node)
      (private:parse-descriptor document node (make-eq-hashtable))]
    [(document node visited)
      (let ([node (dereference-index-node node)])
        (and (not (hashtable-ref visited node #f))
          (begin
            (hashtable-set! visited node #t)
            (let* ([collection (private:collect-identifiers node)]
                [predicator (private:find-reference 'predicator collection)]
                [constructor (private:find-reference 'constructor collection)]
                [parent-reference (private:parent-reference document node)]
                [parent
                  (and parent-reference
                    (let ([parent-node
                            (identifier-reference-initialization-index-node parent-reference)])
                      (and (index-node? parent-node)
                        (private:parse-descriptor
                          (identifier-reference-document parent-reference)
                          parent-node visited))))]
                [fields (private:direct-fields node collection)])
              (and predicator constructor
                (make-private:record-descriptor
                  document node predicator constructor parent fields
                  (and (private:has-protocol? node) #t)))))))]))

(define (private:all-fields descriptor)
  (append
    (if (private:record-descriptor-parent descriptor)
      (private:all-fields (private:record-descriptor-parent descriptor))
      '())
    (private:record-descriptor-fields descriptor)))

(define (private:custom-protocol? descriptor)
  (or (private:record-descriptor-protocol? descriptor)
    (and (private:record-descriptor-parent descriptor)
      (private:custom-protocol? (private:record-descriptor-parent descriptor)))))

(define (private:field-current-types field)
  (let ([types
          (identifier-reference-type-expressions
            (private:field-descriptor-getter field))])
    (if (and (pair? types) (for-all inner:lambda? types))
      (map inner:lambda-return types)
      '(something?))))

(define (private:default-field-types descriptor)
  (let ([parent (private:record-descriptor-parent descriptor)])
    (append
      (if parent
        (map private:field-current-types (private:all-fields parent))
        '())
      (map (lambda (_) '(something?)) (private:record-descriptor-fields descriptor)))))

(define (private:record-domain descriptor)
  (private:record-descriptor-predicator descriptor))

(define (private:product-at-most? options limit)
  (let loop ([rest options] [product 1])
    (cond
      [(> product limit) #f]
      [(null? rest) #t]
      [else (loop (cdr rest) (* product (length (car rest))))])))

(define (private:field-combinations options)
  (let ([bounded
          (if (private:product-at-most? options PRIVATE-MAX-CONSTRUCTOR-SIGNATURES)
            options
            (map
              (lambda (candidates)
                (if (> (length candidates) 1) '(something?) candidates))
              options))])
    (apply cartesian-product bounded)))

(define (private:attach-binder! reference)
  (let ([binder (identifier-reference-index-node reference)])
    (when (and (index-node? binder)
        (not (memq reference (index-node-substitution-list binder))))
      (extend-index-node-substitution-list binder reference))))

(define (private:install-descriptor! descriptor field-options)
  (let* ([record-domain (private:record-domain descriptor)]
      [parent (private:record-descriptor-parent descriptor)]
      [boolean (construct-type-expression-with-meta 'boolean?)]
      [void (construct-type-expression-with-meta 'inner:void?)]
      [fields (private:all-fields descriptor)]
      [own-fields (private:record-descriptor-fields descriptor)]
      [own-options (list-tail field-options (- (length fields) (length own-fields)))]
      [combinations (private:field-combinations field-options)])
    (for-each private:attach-binder!
      (cons (private:record-descriptor-predicator descriptor)
        (cons (private:record-descriptor-constructor descriptor)
          (apply append
            (map
              (lambda (field)
                (let ([getter (private:field-descriptor-getter field)]
                    [setter (private:field-descriptor-setter field)])
                  (if setter (list getter setter) (list getter))))
              own-fields)))))
    (when parent
      (identifier-reference-parents-set! record-domain
        (list (private:record-domain parent))))
    (identifier-reference-type-expressions-set!
      (private:record-descriptor-predicator descriptor)
      `((,boolean <- (inner:list? something?))))
    (identifier-reference-type-expressions-set!
      (private:record-descriptor-constructor descriptor)
      (if (private:custom-protocol? descriptor)
        `((,record-domain <- (inner:list? something? ...)))
        (map
          (lambda (field-types)
            `(,record-domain <- (inner:list? ,@field-types)))
          combinations)))
    (for-each
      (lambda (field field-types)
        (let ([getter (private:field-descriptor-getter field)]
            [setter (private:field-descriptor-setter field)])
          (identifier-reference-type-expressions-set! getter
            (map
              (lambda (field-type)
                `(,field-type <- (inner:list? ,record-domain)))
              field-types))
          (when setter
            (identifier-reference-type-expressions-set! setter
              (map
                (lambda (field-type)
                  `(,void <- (inner:list? ,record-domain ,field-type)))
                field-types)))))
      own-fields own-options)))

(define (define-record-type-process document index-node)
  (let ([descriptor (private:parse-descriptor document index-node)])
    (when descriptor
      (private:install-descriptor!
        descriptor (private:default-field-types descriptor)))))

(define (private:record-definition? node)
  (let ([expression (private:expression node)])
    (and (list? expression)
      (not (null? expression))
      (eq? 'define-record-type (car expression)))))

(define (private:collect-record-nodes document)
  (let walk ([nodes (document-index-node-list document)]
      [visited (make-eq-hashtable)] [result '()])
    (if (null? nodes)
      (reverse result)
      (let ([node (dereference-index-node (car nodes))])
        (if (hashtable-ref visited node #f)
          (walk (cdr nodes) visited result)
          (begin
            (hashtable-set! visited node #t)
            (walk (append (index-node-children node) (cdr nodes)) visited
              (if (private:record-definition? node) (cons node result) result))))))))

(define (private:collect-applications document)
  (let walk ([nodes (document-index-node-list document)]
      [visited (make-eq-hashtable)] [result '()])
    (if (null? nodes)
      result
      (let ([node (dereference-index-node (car nodes))])
        (if (hashtable-ref visited node #f)
          (walk (cdr nodes) visited result)
          (begin
            (hashtable-set! visited node #t)
            (let* ([children (index-node-children node)]
                [head (and (pair? children) (car children))]
                [name
                  (and head
                    (not (index-node-quote? node))
                    (not (index-node-quasiquote? node))
                    (not (index-node-syntax? node))
                    (not (index-node-quasisyntax? node))
                    (private:expression head))])
              (walk (append children (cdr nodes)) visited
                (if (and head (symbol? name) (pair? (cdr children)))
                  (cons (list name node (cdr children)) result)
                  result)))))))))

(define (private:constructor-reference=? candidate constructor)
  (or (eq? candidate constructor)
    (memq constructor (root-ancestor candidate))))

(define (private:call-matches? document constructor name call)
  (and (eq? name (car call))
    (find
      (lambda (reference)
        (private:constructor-reference=? reference constructor))
      (find-available-references-for document (cadr call) name))))

(define (private:refine-call! call field-count environment)
  (let ([arguments (caddr call)])
    (if (not (= (length arguments) field-count))
      '()
      (map
        (lambda (argument)
          (filter
            (lambda (type)
              (and (type:solved? type) (not (eq? 'something? type))))
            (type:interpret-result-list argument environment)))
        arguments))))

(define (private:merge-field-candidates calls-results)
  (if (null? calls-results)
      '()
      (let loop ([rest (cdr calls-results)]
          [merged (car calls-results)])
        (if (null? rest)
          merged
          (loop (cdr rest)
            (map
              (lambda (old new) (dedupe-deduped old new))
              merged (car rest)))))))

(define (private:refine-descriptor! document descriptor applications deadline)
  (unless (or (private:custom-protocol? descriptor)
        (>= (private:now-ms) deadline))
    (let* ([fields (private:all-fields descriptor)]
        [constructor (private:record-descriptor-constructor descriptor)]
        [name (identifier-reference-identifier constructor)]
        [calls
          (filter
            (lambda (call)
              (private:call-matches? document constructor name call))
            applications)]
        [environment
          (make-type:environment '()
            (make-type:resource-context 8 32 2000 deadline 10000))]
        [call-results
          (map
            (lambda (call)
              (private:refine-call! call (length fields) environment))
            calls)])
      (unless (type:resource-context-degraded?
                (type:environment-resource-context environment))
        (let* ([merged (private:merge-field-candidates call-results)]
            [defaults (private:default-field-types descriptor)]
            [types
              (if (= (length merged) (length defaults))
                (map
                  (lambda (candidates default)
                    (if (and (pair? candidates)
                          (<= (length candidates) PRIVATE-MAX-FIELD-CANDIDATES))
                      candidates
                      default))
                  merged defaults)
                defaults)])
          (private:install-descriptor! descriptor types))))))

(define (record-types-substitutions-for! document)
  (let ([deadline (+ (private:now-ms) PRIVATE-MAX-REFINEMENT-MS-PER-DOCUMENT)])
    (guard (exception [else (void)])
      (let ([record-nodes (private:collect-record-nodes document)])
        (unless (null? record-nodes)
          (let* ([descriptors
                   (filter
                     (lambda (descriptor) descriptor)
                     (map
                       (lambda (node) (private:parse-descriptor document node))
                       record-nodes))]
              [applications (private:collect-applications document)])
            (for-each
              (lambda (descriptor)
                (private:refine-descriptor! document descriptor applications deadline))
              descriptors)))))))
)
