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
  (scheme-langserver analysis type domain-specific-language interpreter))

(define fixture
  (string-append (current-directory) "/tests/resources/workspace-fixtures/nothing"))
(define workspace (init-workspace fixture 'txt 'r6rs #f #t))
(define document
  (file-node-document
    (walk-file (workspace-file-node workspace) (string-append fixture "/lib.scm.txt"))))
(define root (car (document-index-node-list document)))

(define (find-define-return name)
  (let loop ([children (index-node-children root)])
    (if (null? children)
      #f
      (let* ([child (car children)]
          [expression (annotation-stripped (index-node-datum/annotations child))]
          [kids (index-node-children child)])
        (if (and (list? expression) (>= (length expression) 3)
              (eq? 'define (car expression)))
          (cond
            [(eq? name (cadr expression)) (caddr kids)]
            [(and (list? (cadr expression)) (eq? name (caadr expression)))
              (list-ref kids (- (length kids) 1))]
            [else (loop (cdr children))])
          (loop (cdr children)))))))

(define (atom-identifier candidate)
  (if (identifier-reference? candidate)
    (identifier-reference-identifier candidate)
    candidate))

(define (result-atoms name)
  (map atom-identifier
    (type:interpret-result-list (find-define-return name))))

(test-begin "non-returning procedures produce bottom")
  (for-each
    (lambda (name)
      (test-equal '(nothing?) (result-atoms name)))
    '(boom abort-now raise-now exit-now))
(test-end)

(test-begin "bottom is absorbed by ordinary return candidates")
  (let ([atoms (result-atoms 'choose)])
    (test-assert (not (memq 'nothing? atoms)))
    (test-assert (find (lambda (atom) (memq atom '(number? fixnum? integer?))) atoms)))
(test-end)

(test-begin "continuable exceptions remain unknown")
  (test-equal '(something?) (result-atoms 'continuable))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
