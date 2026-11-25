(library (scheme-langserver analysis type substitutions rules record)
  (export define-record-type-process)
  (import
    (chezscheme)

    (scheme-langserver virtual-file-system index-node)

    (scheme-langserver analysis identifier reference)
    (scheme-langserver analysis identifier meta)
    (scheme-langserver analysis identifier util))

(define-record-type private:field-descriptor
  (fields getter setter))
(define-record-type private:record-descriptor
  (fields predicator constructor parent fields protocol?))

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
                  predicator constructor parent fields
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

(define (private:record-domain descriptor)
  (private:record-descriptor-predicator descriptor))

(define (private:attach-binder! reference)
  (let ([binder (identifier-reference-index-node reference)]
      [expressions
        (if (eq? 'predicator (identifier-reference-type reference))
          (identifier-reference-type-expressions reference)
          (list reference))])
    (when (index-node? binder)
      (for-each
        (lambda (expression)
          (unless (memq expression (index-node-substitution-list binder))
            (extend-index-node-substitution-list binder expression)))
        expressions))))

(define (private:install-descriptor! descriptor)
  (let* ([record-domain (private:record-domain descriptor)]
      [parent (private:record-descriptor-parent descriptor)]
      [boolean (construct-type-expression-with-meta 'boolean?)]
      [void (construct-type-expression-with-meta 'inner:void?)]
      [fields (private:all-fields descriptor)]
      [own-fields (private:record-descriptor-fields descriptor)])
    (identifier-reference-type-expressions-set!
      (private:record-descriptor-predicator descriptor)
      `((,boolean <- (inner:list? something?))))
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
      (private:record-descriptor-constructor descriptor)
      (if (private:custom-protocol? descriptor)
        `((,record-domain <- (inner:list? something? ...)))
        `((,record-domain
           <- (inner:list? ,@(map (lambda (_) 'something?) fields))))))
    (for-each
      (lambda (field)
        (let ([getter (private:field-descriptor-getter field)]
            [setter (private:field-descriptor-setter field)])
          (identifier-reference-type-expressions-set! getter
            `((something? <- (inner:list? ,record-domain))))
          (when setter
            (identifier-reference-type-expressions-set! setter
              `((,void <- (inner:list? ,record-domain something?)))))))
      own-fields)))

(define (define-record-type-process document index-node)
  (let ([descriptor (private:parse-descriptor document index-node)])
    (when descriptor
      (private:install-descriptor! descriptor))))
)
