#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022-NOW WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)

  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system document)

  (scheme-langserver analysis workspace)
  (scheme-langserver analysis type substitutions generator)
  (scheme-langserver analysis document-checker type-mismatches))

(define fixture
  (string-append (current-directory) "/tests/resources/workspace-fixtures/type-mismatch"))
(define workspace (init-workspace fixture 'txt 'r6rs #f #t))
(define target-file-node
  (walk-file (workspace-file-node workspace) (string-append fixture "/lib.scm.txt")))
(define target-document (file-node-document target-file-node))

(define (mismatches)
  (filter
    (lambda (diagnosis)
      (and (>= (length diagnosis) 6)
        (string=? "type-mismatch" (list-ref diagnosis 5))))
    (document-diagnoses target-document)))

(test-begin "basic keeps the 2.2.0 behavior without type-mismatch diagnostics")
  (test-equal 0 (length (mismatches)))
(test-end)

(test-begin "advance reports only definite empty intersections")
  (parameterize ([type-inference-advanced? #t])
    (check-type-mismatches target-document))
  (test-equal 1 (length (mismatches)))
  (test-equal "type" (list-ref (car (mismatches)) 4))
  (test-equal 2 (caddr (car (mismatches))))
(test-end)

(test-begin "advance type mismatch checking is idempotent")
  (parameterize ([type-inference-advanced? #t])
    (check-type-mismatches target-document))
  (test-equal 1 (length (mismatches)))
(test-end)

(test-begin "basic removes stale advance diagnostics without deep checking")
  (parameterize ([type-inference-advanced? #t])
    (check-type-mismatches target-document))
  (test-equal 1 (length (mismatches)))
  (check-type-mismatches target-document)
  (test-equal 0 (length (mismatches)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
