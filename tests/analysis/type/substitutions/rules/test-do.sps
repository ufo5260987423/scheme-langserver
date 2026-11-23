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

  (scheme-langserver util test)

  (scheme-langserver analysis workspace)
  (scheme-langserver analysis identifier reference)
  (scheme-langserver analysis type domain-specific-language interpreter)
  (scheme-langserver analysis type substitutions generator))

(define fixture
  (string-append (current-directory) "/tests/resources/workspace-fixtures/do-type"))
(define workspace (init-workspace fixture 'txt 'r6rs #f #f))
(define target-file-node
  (walk-file (workspace-file-node workspace) (string-append fixture "/lib.scm.txt")))
(define target-document (file-node-document target-file-node))
(define root-index-node (car (document-index-node-list target-document)))

(define (find-do-node procedure-name)
  (find-index-node-recursive
    (lambda (node)
      (let ([expression (annotation-stripped-expression node)])
        (and (list? expression) (not (null? expression)) (eq? 'do (car expression)))))
    (find-define-by-name root-index-node procedure-name)))

(define single-result-node (find-do-node 'single-result))
(define multiple-results-node (find-do-node 'multiple-results))
(define no-results-node (find-do-node 'no-results))

(construct-substitutions-for target-document)

(define (has-type? results identifier)
  (and
    (find
      (lambda (result)
        (and (identifier-reference? result)
          (eq? identifier (identifier-reference-identifier result))))
      results)
    #t))

(test-begin "do uses its result expression as the return type")
  (test-assert (index-node? single-result-node))
  (let ([results (type:interpret-result-list single-result-node)])
    (test-equal #t
      (has-type? results 'string?))
    (test-equal #f
      (has-type? results 'symbol?)))
(test-end)

(test-begin "do uses only the last result expression")
  (test-assert (index-node? multiple-results-node))
  (let ([results (type:interpret-result-list multiple-results-node)])
    (test-equal #t
      (has-type? results 'symbol?))
    (test-equal #f
      (has-type? results 'string?)))
(test-end)

(test-begin "do without result expressions stays conservative")
  (test-assert (index-node? no-results-node))
  (test-assert (null? (index-node-substitution-list no-results-node)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
