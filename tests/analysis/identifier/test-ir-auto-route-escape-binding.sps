#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
;; Binding inside the call span, uses OUTSIDE it (ir-auto-route):
;;   (defvar x) expands to (define x 42), used later at (+ x 1).
;; The use-driven IR entries are all dropped by the call-span filter, so
;; merge-use-less-bindings must not treat them as covering the binding:
;; the binding itself must still materialize (anchored at the call-site x).
;; Uses outside the span remain unresolved by design (per-call-site rule).
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)

  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system index-node)
  (scheme-langserver virtual-file-system document)

  (scheme-langserver analysis identifier reference)
  (scheme-langserver analysis identifier expander ir-auto-route)
  (scheme-langserver analysis workspace))

(ir-auto-route:enabled? #t)

(define fixture
  (string-append (current-directory) "/tests/resources/workspace-fixtures/ir-escape-binding"))
(define consumer-path (string-append fixture "/consumer.scm.txt"))

;; nth (0-based) occurrence of `sub` in `text`
(define (nth-bias text sub n)
  (let ([l (string-length sub)])
    (let loop ([i 0] [k 0])
      (cond
        [(> i (- (string-length text) l)) #f]
        [(and (string=? (substring text i (+ i l)) sub) (= k n)) i]
        [(string=? (substring text i (+ i l)) sub) (loop (+ i 1) (+ k 1))]
        [else (loop (+ i 1) k)]))))

(define text (call-with-input-file consumer-path get-string-all))
;; the x in "(defvar x)" -- binding position, inside the call span
(define binding-bias (+ (nth-bias text " x)" 0) 1))
;; the x in "(+ x 1)" -- use position, outside the call span
(define use-bias (+ (nth-bias text "+ x" 0) 3))

(test-begin "ir-auto-route: binding inside span, uses outside span")
  (let* ([workspace-instance (init-workspace fixture 'txt 'r6rs #f #f)]
      [document (file-node-document
                  (walk-file (workspace-file-node workspace-instance) consumer-path))]
      [index-node-list (document-index-node-list document)]
      [stats (ir-auto-route:stats)]
      [binding-node (pick-index-node-from index-node-list binding-bias)]
      [use-node (pick-index-node-from index-node-list use-bias)])
    (test-assert "IR path took the call site" (>= (car stats) 1))

    (let ([x-refs (find-available-references-for document binding-node 'x)])
      (test-assert "binding with only out-of-span uses still materializes"
        (not (null? x-refs)))
      (test-assert "the binding anchors at the call-site x"
        (and (not (null? x-refs))
          (= binding-bias
            (index-node-start (identifier-reference-index-node (car x-refs)))))))

    (test-assert "out-of-span use stays unresolved (per-call-site boundary)"
      (null? (find-available-references-for document use-node 'x))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
