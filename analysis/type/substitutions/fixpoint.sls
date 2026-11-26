(library (scheme-langserver analysis type substitutions fixpoint)
  (export 
    fixpoint-substitutions-for!
    fixpoint-note-group!
    fixpoint-find-calls
    fixpoint-clear-document!)
  (import
    (chezscheme)

    (scheme-langserver virtual-file-system document)
    (scheme-langserver virtual-file-system index-node)

    (scheme-langserver analysis identifier util)

    (scheme-langserver util dedupe)
    (scheme-langserver util time)

    (scheme-langserver analysis type domain-specific-language interpreter)
    (scheme-langserver analysis type domain-specific-language inner-type-checker))

;; Solve direct/mutual recursive defines and named lets. R0 severs recursive
;; calls to obtain base-case candidates; each round then binds calls to the
;; previous candidates and re-interprets the return nodes. Stop at a stable
;; candidate set or a cap. Successful candidates replace the recursive calls'
;; substitutions; failures restore the originals. Candidates remain sound
;; over-approximations. Mutually recursive define groups are solved jointly.
;; Higher-order recursion is out of scope; same-named shadowing is not
;; distinguished.

(define PRIVATE-MAX-FIXPOINT-ROUNDS 6)
(define PRIVATE-MAX-FIXPOINT-ATOMS 32)

;; Skip oversized groups and bound each document by wall-clock time. The
;; interpreter receives the same deadline.
(define PRIVATE-MAX-FIXPOINT-MS-PER-DOCUMENT 50)
(define PRIVATE-MAX-GROUP-RETURN-NODES 500)

;; The define/let rules always collect groups during the generator walk.
;; This pass merges and solves them only under type-inference-advanced?.

(define private:budget-tag 'private:fixpoint-budget)

;; Per-document accumulator; a side table preserves the document/FASL layout.
(define private:raw-groups (make-eq-hashtable))

(define (fixpoint-note-group! document group)
  (hashtable-update! private:raw-groups document
    (lambda (groups) (cons group groups)) '()))

(define (fixpoint-clear-document! document)
  (hashtable-delete! private:raw-groups document))

;; Return ((node . head-symbol) ...) for symbol-headed applications. Name
;; filtering happens during merge/solve. The visited set handles cyclic
;; literals and avoids revisiting shared subtrees.
(define (fixpoint-find-calls body)
  (let loop ([nodes body] [visited (make-eq-hashtable)])
    (if (null? nodes)
      '()
      (let ([node (dereference-index-node (car nodes))])
        (if (hashtable-ref visited node #f)
          (loop (cdr nodes) visited)
          (begin
            (hashtable-set! visited node #t)
            (append
              (cond
                [(private-application-head node)
                 => (lambda (head) (list (cons node head)))]
                [else '()])
              (loop (index-node-children node) visited)
              (loop (cdr nodes) visited))))))))

;; Return the head symbol of an application-shaped node.
(define (private-application-head node)
  (let* ([children (index-node-children node)]
      [head (and (pair? children) (car children))])
    (and head
      (let ([expr (annotation-stripped (index-node-datum/annotations head))])
        (and (symbol? expr) expr)))))

(define (private:budget-exceeded? ex)
  (eq? ex private:budget-tag))

(define (fixpoint-substitutions-for! document)
  (let ([raw (hashtable-ref private:raw-groups document '())])
    ;; Consume once so reanalysis cannot accumulate duplicates.
    (hashtable-delete! private:raw-groups document)
    (let ([deadline (+ (current-time-ms) PRIVATE-MAX-FIXPOINT-MS-PER-DOCUMENT)])
      (guard (ex [else
                  (unless (private:budget-exceeded? ex)
                    ;; Budget exhaustion is silent; other failures degrade
                    ;; with a diagnosis instead of breaking the generator.
                    (append-new-diagnoses
                      document
                      `(0 0 2
                        ,(string-append "Recursive fixpoint warning: "
                            (if (condition? ex) (condition-message ex) "unknown"))
                        "type" "type-fixpoint-warning")))
                  (void)])
        (for-each
          (lambda (group) (private:solve-group! group deadline))
          (private:merge-groups raw))))))
;; group = (kind names return-nodes call-nodes); call-node = (node . name)
(define (private:solve-group! group deadline)
  (when (< (current-time-ms) deadline)
    (let* ([names (cadr group)]
        [return-nodes (caddr group)]
        [my-calls
          (filter
            (lambda (call) (find (lambda (n) (eq? n (cdr call))) names))
            (cadddr group))]
        [call-nodes (map car my-calls)])
      (unless (or (null? call-nodes)
              (> (private:group-return-size return-nodes)
                PRIVATE-MAX-GROUP-RETURN-NODES))
        (let ([saved (map (lambda (n) (cons n (index-node-substitution-list n))) call-nodes)])
          (guard (ex [else
                      (private:restore-substitutions! saved)
                      (when (private:budget-exceeded? ex) (raise ex))])
            ;; R0: sever recursive calls and keep only solved base cases.
            (for-each
              (lambda (n) (index-node-substitution-list-set! n '()))
              call-nodes)
            (private:check-budget! deadline)
            (let ([r0 (private:interpret-union return-nodes deadline)])
              (if (private:worthwhile? r0)
                (private:iterate! return-nodes call-nodes r0 0 deadline)
                (private:restore-substitutions! saved)))))))))

;; Count shared nodes once and stop after exceeding the cap.
(define (private:group-return-size return-nodes)
  (let ([visited (make-eq-hashtable)])
    (fold-left
      (lambda (acc node) (private:count-subtree node visited acc (+ PRIVATE-MAX-GROUP-RETURN-NODES 1)))
      0
      return-nodes)))

(define (private:count-subtree node visited acc limit)
  (cond
    [(> acc limit) acc]
    [(not (index-node? node)) acc]
    [(hashtable-ref visited node #f) acc]
    [else
      (hashtable-set! visited node #t)
      (fold-left
        (lambda (a child) (private:count-subtree child visited a limit))
        (+ acc 1)
        (index-node-children node))]))

(define (private:check-budget! deadline)
  (when (>= (current-time-ms) deadline)
    (raise private:budget-tag)))

(define (private:iterate! return-nodes call-nodes current i deadline)
  (cond
    [(or (>= i PRIVATE-MAX-FIXPOINT-ROUNDS)
        (> (private:count-atoms current) PRIVATE-MAX-FIXPOINT-ATOMS))
      ;; Round/atom caps keep the current over-approximation.
      (private:finalize! call-nodes current)]
    [else
      (for-each
        (lambda (n) (index-node-substitution-list-set! n current))
        call-nodes)
      (let ([next (private:interpret-union return-nodes deadline)])
        (private:check-budget! deadline)
        (if (equal? (private:sort-candidates next) (private:sort-candidates current))
          (private:finalize! call-nodes next)
          (private:iterate! return-nodes call-nodes next (+ i 1) deadline)))]))

(define (private:interpret-union return-nodes deadline)
  ;; Preserve Bottom until solved candidates have been collected.
  (let ([environment
          (make-type:environment '()
            (make-type:resource-context deadline) #t)])
    (fold-left
      (lambda (acc r)
        (dedupe-deduped acc
          (filter
            ;; Do not let the top placeholder poison the estimate.
            (lambda (c) (not (eq? 'something? c)))
            (filter type:solved? (type:interpret-result-list r environment)))))
      '()
      return-nodes)))

(define (private:worthwhile? candidates)
  (not (null? candidates)))

(define (private:finalize! call-nodes final)
  ;; Replace the old cyclic chain with the converged candidates.
  (for-each
    (lambda (n) (index-node-substitution-list-set! n final))
    call-nodes))

(define (private:restore-substitutions! saved)
  (for-each
    (lambda (pair) (index-node-substitution-list-set! (car pair) (cdr pair)))
    saved))

(define (private:count-atoms expression)
  (cond
    [(null? expression) 0]
    [(list? expression)
      (fold-left + 0 (map private:count-atoms expression))]
    [else 1]))

(define (private:sort-candidates candidates)
  (list-sort
    (lambda (a b)
      (string<? (private:candidate->string a) (private:candidate->string b)))
    candidates))

(define (private:candidate->string candidate)
  (guard (ex [else "#raw"])
    (inner:type->string candidate)))

;; Merge mutually recursive define groups; named-let groups stay standalone.
(define (private:merge-groups raw-groups)
  (let* ([define-groups (filter (lambda (g) (eq? 'define (car g))) raw-groups)]
      [other-groups (filter (lambda (g) (not (eq? 'define (car g)))) raw-groups)]
      [merged (private:merge-pass define-groups)])
    (append other-groups (map private:normalize-group merged))))

(define (private:merge-pass groups)
  ;; Merge transitively connected groups.
  (let ([merged (private:merge-once groups)])
    (if (= (length merged) (length groups))
      merged
      (private:merge-pass merged))))

(define (private:merge-once groups)
  (cond
    [(null? groups) '()]
    [else
      (let* ([first (car groups)]
          [first-names (cadr first)]
          [first-call-names (map cdr (cadddr first))]
          [related?
            (lambda (g)
              (let ([g-names (cadr g)]
                  [g-call-names (map cdr (cadddr g))])
                (or
                  (find
                    (lambda (n) (find (lambda (fn) (eq? fn n)) first-names))
                    g-call-names)
                  (find
                    (lambda (n) (find (lambda (gn) (eq? gn n)) g-names))
                    first-call-names))))])
        (cons
          (private:join-groups (cons first (filter related? (cdr groups))))
          (private:merge-once
            (filter (lambda (g) (not (related? g))) (cdr groups)))))]))

(define (private:join-groups groups)
  (if (null? (cdr groups))
    (car groups)
    `(define
      ,(apply append (map cadr groups))
      ,(apply append (map caddr groups))
      ,(apply append (map cadddr groups)))))

;; Drop call nodes shared by merged clauses.
(define (private:normalize-group group)
  (let ([seen (make-eq-hashtable)])
    `(,(car group)
      ,(cadr group)
      ,(caddr group)
      ,(filter
        (lambda (call)
          (if (hashtable-ref seen (car call) #f)
            #f
            (begin (hashtable-set! seen (car call) #t) #t)))
        (cadddr group)))))

)
