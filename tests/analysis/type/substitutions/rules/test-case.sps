#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)

  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system index-node)
  (scheme-langserver virtual-file-system document)

  (scheme-langserver util contain)
  (scheme-langserver util test)

  (scheme-langserver analysis workspace)
  (scheme-langserver analysis identifier meta)
  (scheme-langserver analysis type domain-specific-language interpreter)
  (scheme-langserver analysis type substitutions generator))

(define fixture
  (string-append (current-directory) "/tests/resources/workspace-fixtures/case-type"))
(define workspace (init-workspace fixture 'txt 'r6rs #f #f))
(define target-file-node
  (walk-file (workspace-file-node workspace) (string-append fixture "/lib.scm.txt")))
(define target-document (file-node-document target-file-node))
(define root-index-node (car (document-index-node-list target-document)))
(define (find-case-node procedure-name)
  (find-index-node-recursive
    (lambda (node)
      (let ([expression (annotation-stripped-expression node)])
        (and (list? expression) (not (null? expression)) (eq? 'case (car expression)))))
    (find-define-by-name root-index-node procedure-name)))

(define (find-dispatch-variable case-node)
  (find-index-node-recursive
    (lambda (node)
      (and (index-node-symbol? node)
        (eq? 'x (index-node-expression node))))
    case-node))

(define case-node (find-case-node 'classify))
(define multiple-case-node (find-case-node 'classify-multiple))
(define literals-case-node (find-case-node 'classify-literals))
(define bare-vector-case-node (find-case-node 'classify-bare-vector))
(define bare-vector-node
  (define-node->name-node (find-define-by-name root-index-node 'bare-vector)))

(construct-substitutions-for target-document)

(test-begin "case type rule is routed and collects clause results")
  (test-assert (index-node? case-node))
  (let ([results (type:interpret-result-list case-node)])
    (for-each
      (lambda (expected)
        (test-equal (symbol->string expected) #t
          (contain? results (construct-type-expression-with-meta expected))))
      '(string? symbol? char?)))
(test-end)

(test-begin "case keys constrain dispatch without leaking clause bodies")
  (test-assert (index-node? multiple-case-node))
  (let ([results (type:interpret-result-list (find-dispatch-variable multiple-case-node))])
    (test-equal #t
      (contain? results (construct-type-expression-with-meta 'fixnum?)))
    (test-equal #f
      (contain? results (construct-type-expression-with-meta 'string?)))
    (test-equal #f
      (find
        (lambda (result)
          (and (list? result) (not (null? result)) (eq? 'inner:list? (car result))))
        results)))
(test-end)

(test-begin "case uses only the last clause body as its return")
  (let ([results (type:interpret-result-list multiple-case-node)])
    (test-equal #t
      (contain? results (construct-type-expression-with-meta 'symbol?)))
    (test-equal #t
      (contain? results (construct-type-expression-with-meta 'char?)))
    (test-equal #f
      (contain? results (construct-type-expression-with-meta 'string?))))
(test-end)

(test-begin "quoted compound literals retain their element types")
  (test-assert (index-node? literals-case-node))
  (let ([results (type:interpret-result-list literals-case-node)])
    (for-each
      (lambda (label expected)
        (test-equal label #t
          (contain? results (construct-type-expression-with-meta expected))))
      '("quoted list" "quoted vector" "empty quoted list")
      '((inner:list? symbol?) (inner:vector? symbol?) (inner:list?))))
(test-end)

(test-begin "bare vectors are self-evaluating literals")
  (let ([results (type:interpret-result-list bare-vector-node)])
    (test-equal #t
      (contain?
        results
        (construct-type-expression-with-meta '(inner:vector? symbol? string? fixnum?)))))
  (let ([results (type:interpret-result-list bare-vector-case-node)])
    (test-equal #t
      (contain? results (construct-type-expression-with-meta '(inner:vector? symbol?))))
    (test-equal #t
      (contain? results (construct-type-expression-with-meta 'char?))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
