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
(define define-node (find-define-by-name root-index-node 'known-application))
(define application-node (car (reverse (index-node-children define-node))))

(construct-substitutions-for target-document)

(test-begin "application interprets the callee with its arguments")
  (test-equal #t
    (contain?
      (type:interpret-result-list application-node)
      (construct-type-expression-with-meta 'integer?)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
