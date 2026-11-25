#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022-2023 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)

  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system index-node)
  (scheme-langserver virtual-file-system document)

  (scheme-langserver util test)

  (scheme-langserver analysis workspace)
  (scheme-langserver analysis identifier reference)

  (scheme-langserver analysis type domain-specific-language interpreter)
  (scheme-langserver analysis type domain-specific-language inner-type-checker)

  (scheme-langserver analysis type substitutions generator))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (get-first-ref doc root-node name)
  (let ([refs (find-available-references-for doc root-node name)])
    (if (null? refs) #f (car refs))))

;; Find a usage node inside any (define ...) body at top level.
(define (find-usage-node root-node name)
  (let loop ([children (index-node-children root-node)])
    (if (null? children)
      #f
      (let ([child (car children)])
        (or (and (index-node? child)
              (let ([expr (annotation-stripped (index-node-datum/annotations child))])
                (and (list? expr) (not (null? expr)) (eq? 'define (car expr))
                  (find-index-node-recursive
                    (lambda (n) (and (index-node? n) (eq? name (annotation-stripped-expression n))))
                    child))))
            (loop (cdr children)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Setup
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define fixture
  (string-append (current-directory) "/tests/resources/workspace-fixtures/record-type"))

(define workspace (init-workspace fixture 'txt 'r6rs #f #f))
(define root-file-node (workspace-file-node workspace))
(define root-library-node (workspace-library-node workspace))
(define target-file-node (walk-file root-file-node (string-append fixture "/point.scm.txt")))
(define target-document (file-node-document target-file-node))
(define root-index-node (car (document-index-node-list target-document)))

(construct-substitutions-for target-document)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Group A: Direct type-expressions set by record.sls
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-begin "record.sls direct type-expressions")

;; Constructor
(let ([make-point-ref (get-first-ref target-document root-index-node 'make-point)])
  (test-assert "constructor ref exists" (identifier-reference? make-point-ref))
  (test-equal "constructor type" 'constructor (identifier-reference-type make-point-ref))
  (let ([tes (identifier-reference-type-expressions make-point-ref)])
    (test-equal "constructor has 1 type-expression" 1 (length tes))
    (test-equal "constructor type string"
      "([identifier-reference point?] <- (inner:list? something? ) ) "
      (inner:type->string (car tes)))))

;; Predicator signatures live on the reference, like the other record identifiers.
(let ([point?-ref (get-first-ref target-document root-index-node 'point?)])
  (test-assert "predicator ref exists" (identifier-reference? point?-ref))
  (test-equal "predicator type" 'predicator (identifier-reference-type point?-ref))
  (let ([tes (identifier-reference-type-expressions point?-ref)])
    (test-equal "predicator has one signature" 1 (length tes))
    (test-equal "predicator type string"
      "([identifier-reference boolean?] <- (inner:list? something? ) ) "
      (inner:type->string (car tes)))))

;; Getter
(let ([point-x-ref (get-first-ref target-document root-index-node 'point-x)])
  (test-assert "getter ref exists" (identifier-reference? point-x-ref))
  (test-equal "getter type" 'getter (identifier-reference-type point-x-ref))
  (let ([tes (identifier-reference-type-expressions point-x-ref)])
    (test-equal "getter has 1 type-expression" 1 (length tes))
    (test-equal "getter type string"
      "(something? <- (inner:list? [identifier-reference point?] ) ) "
      (inner:type->string (car tes)))))

;; Setter
(let ([point-x-set!-ref (get-first-ref target-document root-index-node 'point-x-set!)])
  (test-assert "setter ref exists" (identifier-reference? point-x-set!-ref))
  (test-equal "setter type" 'setter (identifier-reference-type point-x-set!-ref))
  (let ([tes (identifier-reference-type-expressions point-x-set!-ref)])
    (test-equal "setter has 1 type-expression" 1 (length tes))
    (test-equal "setter type string"
      "(inner:void? <- (inner:list? [identifier-reference point?] something? ) ) "
      (inner:type->string (car tes)))))

(test-end)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Group B: trivial.sls substitution generation for local identifiers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-begin "trivial.sls substitutions for local record identifiers")

;; For constructor/getter/setter, trivial.sls attaches the identifier-reference itself
(let ([make-point-node (find-usage-node root-index-node 'make-point)])
  (test-assert "make-point usage node exists" (index-node? make-point-node))
  (let ([subs (index-node-substitution-list make-point-node)])
    ;; The substitution list should contain the identifier-reference itself
    ;; because trivial-process keeps constructors linked to their identifier-reference
    (test-assert "make-point subs contain identifier-reference"
      (find identifier-reference? subs))))

;; Predicator calls carry their boolean signature directly.
(let ([point?-node (find-usage-node root-index-node 'point?)])
  (test-assert "point? usage node exists" (index-node? point?-node))
  (let ([subs (index-node-substitution-list point?-node)])
    (test-assert "point? subs contain its boolean signature"
      (find
        (lambda (item)
          (and (inner:lambda? item)
            (identifier-reference? (inner:lambda-return item))
            (eq? 'boolean? (identifier-reference-identifier (inner:lambda-return item)))))
        subs))))

(test-end)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Group C: interpreter final results
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-begin "interpreter results for record identifiers")

;; Constructor: interpreter reads type-expressions from identifier-reference
(let ([make-point-node (find-usage-node root-index-node 'make-point)])
  (let ([results (type:interpret-result-list make-point-node)])
    (test-assert "constructor interpret result exists" (> (length results) 0))
    (test-equal "constructor interpret string"
      "([identifier-reference point?] <- (inner:list? something? ) ) "
      (inner:type->string (car results)))))

;; Predicator: the call uses its direct boolean signature
(let ([point?-node (find-usage-node root-index-node 'point?)])
  (let ([results (type:interpret-result-list point?-node)])
    (test-assert "predicator interpret result exists" (> (length results) 0))
    (test-equal "predicator interpret string"
      "([identifier-reference boolean?] <- (inner:list? something? ) ) "
      (inner:type->string (car results)))))

;; Getter
(let ([point-x-node (find-usage-node root-index-node 'point-x)])
  (let ([results (type:interpret-result-list point-x-node)])
    (test-assert "getter interpret result exists" (> (length results) 0))
    (test-equal "getter interpret string"
      "(something? <- (inner:list? [identifier-reference point?] ) ) "
      (inner:type->string (car results)))))

;; Setter
(let ([point-x-set!-node (find-usage-node root-index-node 'point-x-set!)])
  (let ([results (type:interpret-result-list point-x-set!-node)])
    (test-assert "setter interpret result exists" (> (length results) 0))
    (test-equal "setter interpret string"
      "(inner:void? <- (inner:list? [identifier-reference point?] something? ) ) "
      (inner:type->string (car results)))))

(test-end)

(test-begin "record parameters keep nominal predicator types")
  (let* ([define-node (find-define-by-name root-index-node 'point-first)]
      [formals (cadr (index-node-children define-node))]
      [parameter (cadr (index-node-children formals))]
      [results (type:interpret-result-list parameter)])
    (test-assert "parameter has the point nominal type"
      (find
        (lambda (result)
          (and (identifier-reference? result)
            (eq? 'point? (identifier-reference-identifier result))))
        results))
    (test-equal #f
      (find inner:lambda? results)))
(test-end)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Group D: constructor returns the predicator as its nominal value type
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-begin "constructor predicator return type")
(let* ([make-point-ref (get-first-ref target-document root-index-node 'make-point)]
    [type-expr (car (identifier-reference-type-expressions make-point-ref))]
    [return (inner:lambda-return type-expr)])
  (test-equal "constructor type is an arrow" 3 (length type-expr))
  (test-assert "constructor returns an identifier-reference"
    (identifier-reference? return))
  (test-equal "return type is point?"
    'point? (identifier-reference-identifier return)))
(test-end)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Group E: predicator type-expressions source consistency
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-begin "predicator type-expressions source consistency")
(let* ([point?-ref (get-first-ref target-document root-index-node 'point?)]
    [point?-node (find-usage-node root-index-node 'point?)]
    [trivial-subs (index-node-substitution-list point?-node)]
    [arrow (car (identifier-reference-type-expressions point?-ref))])
  (test-assert "usage carries the direct boolean signature"
    (find
      (lambda (item)
        (and (inner:lambda? item)
          (identifier-reference? (inner:lambda-return item))
          (eq? 'boolean? (identifier-reference-identifier (inner:lambda-return item)))))
      trivial-subs))
  (test-assert "signature return is identifier-reference"
    (identifier-reference? (inner:lambda-return arrow)))
  (test-equal "signature return is boolean?"
    'boolean?
    (identifier-reference-identifier (inner:lambda-return arrow))))
(test-end)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Group F: record references retain their binder nodes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-begin "record reference binder identity")
(let ([make-point-ref (get-first-ref target-document root-index-node 'make-point)])
  (test-assert "make-point ref exists" (identifier-reference? make-point-ref))
  (test-assert "make-point binder is an index-node"
    (index-node? (identifier-reference-index-node make-point-ref))))
(test-end)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Group G: predicator binder node carries its own signature (P0 fix)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test-begin "predicator binder node signature")

;; The predicator binder carries its direct boolean signature, including at the
;; definition site and in export tooling.
(let ([point?-ref (get-first-ref target-document root-index-node 'point?)])
  (test-assert "point? ref exists" (identifier-reference? point?-ref))
  (let ([binder (identifier-reference-index-node point?-ref)])
    (test-assert "point? binder is an index-node" (index-node? binder))
    (test-assert "binder subs contain the direct boolean signature"
      (find
        (lambda (item)
          (and (inner:lambda? item)
            (identifier-reference? (inner:lambda-return item))
            (eq? 'boolean? (identifier-reference-identifier (inner:lambda-return item)))))
        (index-node-substitution-list binder)))
    (let ([results (type:interpret-result-list binder)])
      (test-assert "binder interpret result exists" (> (length results) 0))
      (test-equal "binder interpret string"
        "([identifier-reference boolean?] <- (inner:list? something? ) ) "
        (inner:type->string (car results))))))

(test-end)

(test-begin "predicator application returns boolean")
  (let* ([check-define (find-define-by-name root-index-node 'check)]
      [check-node (define-node->name-node check-define)]
      [results (type:interpret-result-list check-node)])
    (test-assert
      (find
        (lambda (result)
          (and (identifier-reference? result)
            (eq? 'boolean? (identifier-reference-identifier result))))
        results)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
