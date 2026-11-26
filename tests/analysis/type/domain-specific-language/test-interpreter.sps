#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  ; (rnrs (6))
  (chezscheme)
  (srfi :64 testing)
  (scheme-langserver virtual-file-system index-node)

  (scheme-langserver util contain)

  (scheme-langserver analysis identifier meta)
  (scheme-langserver analysis type domain-specific-language interpreter)
  (only (scheme-langserver analysis type domain-specific-language resource-context)
    type:collect-stream-results
    type:make-cartesian-product-stream))

(test-begin "type:interpret")
  (test-equal
    (type:interpret-result-list (construct-type-expression-with-meta '((number? <- (inner:list? number? number?)) number? number?)))
    (list (construct-type-expression-with-meta 'number?)))
  (test-equal #t
    (contain?
      (let ([v (make-virtual-index-node)])
        (type:interpret-result-list `((,v <- (inner:list? ,v)) ,(construct-type-expression-with-meta 'number?))))
      (construct-type-expression-with-meta 'number?)))
  ;meta-level arrows (rnrs signatures: no real parameter index-nodes
  ;inside) are arity-checked since 2026-11-02 -- a non-matchable call
  ;used to return the return type unconditionally, so (* "a" "b")
  ;against (number? <- (inner:list? number? ...)) still came back
  ;number?. The check is structural (candy shapes, not per-position
  ;types).
  (test-assert
    (null? (type:interpret-result-list
      (construct-type-expression-with-meta '((number? <- (inner:list? number? number?)) number? number? number?)))))
  ;bare STAR-variadic arrow: since 2026-11-04 a single elastic STAR
  ;consumes ZERO arguments ('(a ...) vs '() matches -- the end-zone
  ;blind spot is fixed), so the arrow survives interpretation as a
  ;candidate instead of degrading to no type. The **1 form stays
  ;one-or-more and still disappears.
  (test-assert
    (not (null? (type:interpret-result-list
      (construct-type-expression-with-meta '((number? <- (inner:list? number? ...))))))))
  (test-assert
    (null? (type:interpret-result-list
      (construct-type-expression-with-meta '((number? <- (inner:list? number? **1)))))))
(test-end)

(test-begin "type:->?/<-?/=? ")
  (test-equal #t (type:->? (construct-type-expression-with-meta 'integer?) (construct-type-expression-with-meta 'number?) (make-type:environment '())))
  (test-equal #t (type:->? (construct-type-expression-with-meta 'integer?) (construct-type-expression-with-meta 'real?) (make-type:environment '())))
  (test-equal #f (type:->? (construct-type-expression-with-meta 'number?) (construct-type-expression-with-meta 'integer?) (make-type:environment '())))
  (test-equal #t (type:<-? (construct-type-expression-with-meta 'number?) (construct-type-expression-with-meta 'integer?) (make-type:environment '())))
  (test-equal #f (type:=? (construct-type-expression-with-meta 'number?) (construct-type-expression-with-meta 'integer?) (make-type:environment '())))
  ;a fixed two-element list is the same shape as its explicit pair chain
  (test-equal #t (type:=?
    (construct-type-expression-with-meta '(inner:list? number? number?))
    (construct-type-expression-with-meta '(inner:pair? number? (inner:list? number?)))
    (make-type:environment '())))
  ;function domains are contravariant and return types are covariant
  (test-equal #f (type:->?
    (construct-type-expression-with-meta '(string? <- (inner:list? integer? ...)))
    (construct-type-expression-with-meta '(number? <- (inner:list? number? ...)))
    (make-type:environment '())))
  (test-equal #t (type:->?
    (construct-type-expression-with-meta '(number? <- (inner:list? number? ...)))
    (construct-type-expression-with-meta '(number? <- (inner:list? integer? ...)))
    (make-type:environment '())))
  (test-equal #f (type:->?
    (construct-type-expression-with-meta '(number? <- (inner:list? integer? ...)))
    (construct-type-expression-with-meta '(number? <- (inner:list? number? ...)))
    (make-type:environment '())))
(test-end)

(test-begin "nothing is bottom and disappears from non-empty unions")
  (test-equal #t (type:solved? 'nothing?))
  (test-equal '(nothing?) (type:interpret-result-list 'nothing?))
  (test-equal '(nothing?)
    (type:interpret-result-list
      (construct-type-expression-with-meta '((nothing? <- (inner:list?))))))
  (let ([number-type (construct-type-expression-with-meta 'number?)]
      [node (make-virtual-index-node)]
      [environment (make-type:environment '())])
    (index-node-substitution-list-set! node (list 'nothing? number-type))
    (test-equal (list number-type) (type:interpret-result-list node environment))
    (test-equal (list 'nothing? number-type)
      (type:interpret-result-list node
        (make-type:environment '() (make-type:resource-context) #t)))
    (index-node-substitution-list-set! node '(nothing? nothing?))
    (test-equal '(nothing?) (type:interpret-result-list node environment)))
  (test-equal #t (type:->? 'nothing? (construct-type-expression-with-meta 'number?) (make-type:environment '())))
  (test-equal #f (type:->? (construct-type-expression-with-meta 'number?) 'nothing? (make-type:environment '())))
  (test-equal #t (type:->? 'nothing? 'something? (make-type:environment '())))
  (test-equal #f (type:->? 'something? 'nothing? (make-type:environment '())))
(test-end)

(test-begin "resource context: shared fuel and independent environments")
  (let* ([number-type (construct-type-expression-with-meta 'number?)]
      [leaf (make-virtual-index-node)]
      [middle (make-virtual-index-node)]
      [root (make-virtual-index-node)]
      [context (make-type:resource-context 10 500 50000 #f 3)]
      [environment (make-type:environment '() context)])
    (index-node-substitution-list-set! leaf (list number-type))
    (index-node-substitution-list-set! middle (list leaf))
    (index-node-substitution-list-set! root (list middle))
    (test-equal '(something?) (type:interpret-result-list root environment))
    (test-assert (memq 'fuel (type:resource-context-degradations context)))
    (test-equal (list number-type)
      (type:interpret-result-list root (make-type:environment '()))))
(test-end)

(test-begin "resource context: max-depth reaches nested calls")
  (let* ([number-type (construct-type-expression-with-meta 'number?)]
      [leaf (make-virtual-index-node)]
      [middle (make-virtual-index-node)]
      [root (make-virtual-index-node)]
      [context (make-type:resource-context 2 500 50000 #f 200000)]
      [environment (make-type:environment '() context)])
    (index-node-substitution-list-set! leaf (list number-type))
    (index-node-substitution-list-set! middle (list leaf))
    (index-node-substitution-list-set! root (list middle))
    (test-equal (list leaf) (type:interpret-result-list root environment))
    (test-equal (list leaf)
      (type:interpret-result-list root (make-type:environment '()) '() 2))
    (test-equal (list number-type)
      (type:interpret-result-list root (make-type:environment '()))))
(test-end)

(test-begin "resource context: deadline")
  (let* ([context (make-type:resource-context 0)]
      [environment (make-type:environment '() context)])
    (test-equal '(something?)
      (type:interpret-result-list (construct-type-expression-with-meta 'number?) environment))
    (test-assert (memq 'deadline (type:resource-context-degradations context))))
(test-end)

(test-begin "lazy cartesian product: stop when the result buffer is full")
  (let* ([types
          (map construct-type-expression-with-meta
            '(number? string? char? boolean? symbol? fixnum? bignum? flonum? real? integer?))]
      [left (make-virtual-index-node)]
      [right (make-virtual-index-node)]
      [context (make-type:resource-context 10 3 1000 #f 200000)]
      [environment (make-type:environment '() context)])
    (index-node-substitution-list-set! left types)
    (index-node-substitution-list-set! right types)
    (let ([results
            (type:interpret-result-list `(inner:list? ,left ,right) environment)])
      (test-equal 3 (length results))
      (test-equal (list-head types 3) (map caddr results))
      (test-equal 3 (type:resource-context-cartesian-products context))
      (test-assert (memq 'max-results (type:resource-context-degradations context)))))
(test-end)

(test-begin "lazy cartesian product: duplicate candidates do not multiply work")
  (let* ([number-type (construct-type-expression-with-meta 'number?)]
      [string-type (construct-type-expression-with-meta 'string?)]
      [left (make-virtual-index-node)]
      [right (make-virtual-index-node)]
      [context (make-type:resource-context 10 10 1000 #f 200000)]
      [environment (make-type:environment '() context)])
    (index-node-substitution-list-set! left
      (list number-type number-type string-type string-type))
    (index-node-substitution-list-set! right
      (list number-type number-type string-type string-type))
    (let ([results
            (type:interpret-result-list `(inner:list? ,left ,right) environment)])
      (test-equal 4 (length results))
      (test-equal 4 (type:resource-context-cartesian-products context))
      (test-assert (not (type:resource-context-degraded? context)))))
(test-end)

(test-begin "resource context: default max-results is configurable")
  (let* ([types (map construct-type-expression-with-meta '(number? string?))]
      [left (make-virtual-index-node)]
      [right (make-virtual-index-node)])
    (index-node-substitution-list-set! left types)
    (index-node-substitution-list-set! right types)
    (parameterize ([type:default-max-results 1])
      (let* ([environment (make-type:environment '())]
          [context (type:environment-resource-context environment)]
          [results (type:interpret-result-list `(inner:list? ,left ,right) environment)])
        (test-equal 1 (length results))
        (test-assert (memq 'max-results (type:resource-context-degradations context)))))
    (let ([results (type:interpret-result-list `(inner:list? ,left ,right))])
      (test-equal 4 (length results))))
(test-end)

(test-begin "lazy cartesian product: fuel stops an active stream")
  (let* ([context (make-type:resource-context 10 500 50000 #f 2)]
      [environment (make-type:environment '() context)]
      [stream
        (type:make-cartesian-product-stream environment
          '((number? string?) (char? boolean?)))]
      [results
        (type:collect-stream-results environment stream
          (lambda (combination) (list combination)))])
    (test-equal 2 (length results))
    (test-equal 2 (type:resource-context-steps context))
    (test-equal 2 (type:resource-context-cartesian-products context))
    (test-equal 0 (type:resource-context-fuel context))
    (test-assert (memq 'fuel (type:resource-context-degradations context))))
(test-end)

(test-begin "resource context: allocation statistics and optional byte budget")
  (let* ([number-type (construct-type-expression-with-meta 'number?)]
      [environment (make-type:environment '())]
      [context (type:environment-resource-context environment)])
    (test-equal (list number-type) (type:interpret-result-list number-type environment))
    (test-assert (>= (type:resource-context-allocated-bytes context) 0))
    (test-equal #f (type:resource-context-max-allocated-bytes context))
    (test-equal #f (type:resource-context-degraded? context)))
  (let* ([context (make-type:resource-context 10 500 50000 #f 200000 1)]
      [environment (make-type:environment '() context)])
    (test-equal '(something?)
      (type:interpret-result-list (construct-type-expression-with-meta 'number?) environment))
    (test-assert (> (type:resource-context-allocated-bytes context) 0))
    (test-equal '(something?)
      (type:interpret-result-list (construct-type-expression-with-meta 'number?) environment))
    (test-equal '(max-allocated-bytes) (type:resource-context-degradations context)))
  (parameterize ([type:default-max-allocated-bytes 1])
    (let* ([environment (make-type:environment '())]
        [context (type:environment-resource-context environment)])
      (test-equal '(something?)
        (type:interpret-result-list (construct-type-expression-with-meta 'number?) environment))
      (test-assert (memq 'max-allocated-bytes (type:resource-context-degradations context)))))
(test-end)

(test-begin "non-productive cycle residues are normalized")
  (let* ([number-type (construct-type-expression-with-meta 'number?)]
      [left (make-virtual-index-node)]
      [right (make-virtual-index-node)])
    (index-node-substitution-list-set! left (list right))
    (index-node-substitution-list-set! right (list left number-type))
    (test-equal (list number-type) (type:interpret-result-list left))
    (index-node-substitution-list-set! right (list left))
    (test-equal '(something?) (type:interpret-result-list left))
    (test-equal '((something? <- (inner:list?)))
      (type:interpret-result-list `(,left <- (inner:list?)))))
(test-end)

(test-begin "productive cycles are preserved")
  (let* ([number-type (construct-type-expression-with-meta 'number?)]
      [node (make-virtual-index-node)]
      [pair-type `(inner:pair? ,number-type ,node)])
    (index-node-substitution-list-set! node (list pair-type))
    (test-assert
      (find
        (lambda (candidate)
          (and (list? candidate)
            (= 3 (length candidate))
            (eq? 'inner:pair? (car candidate))
            (eq? node (caddr candidate))))
        (type:interpret-result-list node))))
(test-end)

; (test-begin "debug")
;   (let* ([workspace (init-workspace (string-append (current-directory) "/.akku/lib/industria/crypto/") '() #f #f #f)]
;       [root-file-node (workspace-file-node workspace)]
;       [root-library-node (workspace-library-node workspace)]
;       [target-file-node (walk-file root-file-node (string-append (current-directory) "/.akku/lib/industria/crypto/math.sls"))]
;       [target-document (file-node-document target-file-node)]
;       [target-text (document-text target-document)]
;       [target-index-node (pick-index-node-from (document-index-node-list target-document) (text+position->int target-text 57 12))]
;       [variable (index-node-variable target-index-node)]
;       )
;     (construct-substitution-list-for target-document)
;     (let ([tmp (type:recursive-interpret-result-list variable (make-type:environment (document-substitution-list target-document)))])
;       (pretty-print tmp)))
; (test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
