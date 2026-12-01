#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)
  (scheme-langserver analysis workspace)
  (scheme-langserver analysis identifier meta)
  (scheme-langserver analysis identifier reference)
  (scheme-langserver analysis type domain-specific-language interpreter)
  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system document)
  (scheme-langserver virtual-file-system index-node)
  (scheme-langserver util contain)
  (scheme-langserver util path)
  (scheme-langserver util test))

(define (define-body document name)
  (let* ([root (car (document-index-node-list document))]
      [definition (find-define-by-name root name)])
    (car (reverse (index-node-children definition)))))

(define (has-type? node type)
  (contain?
    (type:interpret-result-list node)
    (construct-type-expression-with-meta type)))

(test-begin "include exports definitions and types")
  (let* ([fixture (string-append (current-directory) "/tests/resources/workspace-fixtures/file-reference")]
      [workspace (init-workspace fixture 'txt 'r6rs #f #t)]
      [body-path (string-append fixture "/body.scm.txt")]
      [consumer-document
        (file-node-document
          (walk-file (workspace-file-node workspace) (string-append fixture "/consumer.scm.txt")))]
      [value-node (define-body consumer-document 'consume)]
      [references (find-available-references-for consumer-document value-node 'included-value)])
    (test-assert "definition points into the included file"
      (find
        (lambda (reference)
          (let ([definition-document (identifier-reference-document reference)])
            (and (not (null? definition-document))
              (string=? body-path (uri->path (document-uri definition-document))))))
        references))
    (test-equal #t (has-type? value-node 'string?))
    (test-equal #t (has-type? (define-body consumer-document 'consume-number) 'number?)))
(test-end)

(test-begin "included file changes invalidate consumers")
  (let* ([fixture (string-append (current-directory) "/tests/resources/workspace-fixtures/file-reference")]
      [workspace (init-workspace fixture 'txt 'r6rs #f #t)]
      [include-path (string-append fixture "/include.scm.txt")]
      [consumer-path (string-append fixture "/consumer.scm.txt")]
      [body-file (walk-file (workspace-file-node workspace) (string-append fixture "/body.scm.txt"))]
      [include-file (walk-file (workspace-file-node workspace) include-path)]
      [consumer-file (walk-file (workspace-file-node workspace) consumer-path)])
    (update-file-node-with-tail workspace body-file
      "(define included-value 42)\n(define (included-number x) (- x 1))\n")
    (test-equal #t (document-refreshable? (file-node-document include-file)))
    (test-equal #t (document-refreshable? (file-node-document consumer-file)))
    (refresh-workspace-for workspace include-file)
    (refresh-workspace-for workspace consumer-file)
    (test-equal #f (document-refreshable? (file-node-document include-file)))
    (test-equal #f (document-refreshable? (file-node-document consumer-file)))
    (test-equal #t (has-type? (define-body (file-node-document consumer-file) 'consume) 'fixnum?)))
(test-end)

(test-begin "missing include reports its own diagnostic")
  (let* ([fixture (string-append (current-directory) "/tests/resources/workspace-fixtures/file-reference")]
      [workspace (init-workspace fixture 'txt 'r6rs #f #f)]
      [missing-document
        (file-node-document
          (walk-file (workspace-file-node workspace) (string-append fixture "/missing.scm.txt")))])
    (test-assert
      (find
        (lambda (diagnose)
          (and (>= (length diagnose) 6)
            (string=? "include" (list-ref diagnose 4))
            (string=? "include-file-not-found" (list-ref diagnose 5))))
        (document-diagnoses missing-document))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
