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
  (string-append (current-directory) "/tests/resources/workspace-fixtures/core-type-rules"))
(define workspace (init-workspace fixture 'txt 'r6rs #f #f))
(define target-document
  (file-node-document
    (walk-file (workspace-file-node workspace) (string-append fixture "/lib.scm.txt"))))
(define root-index-node (car (document-index-node-list target-document)))
(define begin-node
  (find-index-node-recursive
    (lambda (node)
      (let ([expression (annotation-stripped-expression node)])
        (and (pair? expression) (eq? 'begin (car expression)))))
    (find-define-by-name root-index-node 'begin-value)))

(construct-substitutions-for target-document)

(test-begin "begin returns only its last expression")
  (let ([results (type:interpret-result-list begin-node)])
    (test-equal #t (contain? results (construct-type-expression-with-meta 'symbol?)))
    (test-equal #f (contain? results (construct-type-expression-with-meta 'string?)))
    (test-equal #f (contain? results (construct-type-expression-with-meta 'fixnum?))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
