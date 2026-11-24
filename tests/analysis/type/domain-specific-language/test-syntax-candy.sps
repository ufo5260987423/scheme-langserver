#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)
  (scheme-langserver analysis type domain-specific-language syntax-candy))

;; ---------------------------------------------------------------------------
;; A. candy:segmentable?
;; ---------------------------------------------------------------------------
(test-begin "candy:segmentable?")
  (test-equal #t (candy:segmentable? '(a b c)))
  (test-equal #t (candy:segmentable? '(a b ... c)))
  (test-equal #t (candy:segmentable? '(a b **1 c)))
  (test-equal #f (candy:segmentable? '(... a)))
  (test-equal #f (candy:segmentable? '(**1 a)))
  (test-equal #f (candy:segmentable? '(a **1 b **1)))
  (test-equal #f (candy:segmentable? '(a ... b ...)))
  (test-equal #t (candy:segmentable? '()))
(test-end)

;; ---------------------------------------------------------------------------
;; B. candy:matchable?
;; ---------------------------------------------------------------------------
(test-begin "candy:matchable?")
  (test-equal #t (candy:matchable? '(a b c) '(1 2 3)))
  (test-equal #t (candy:matchable? '(a b ... c) '(1 2 3 4 5)))
  (test-equal #t (candy:matchable? '(a ... b) '(1 2)))
  (test-equal #t (candy:matchable? '(a b **1 c) '(1 2 3 4 5)))
  (test-equal #f (candy:matchable? '(a b **1 c) '(1 2)))
  (test-equal #f (candy:matchable? '(a b) '(1)))
(test-end)

;; ---------------------------------------------------------------------------
;; C. candy:match + candy:match-left
;; ---------------------------------------------------------------------------
(test-begin "candy:match-left")
  ;; simple destructuring
  (test-equal
    '((a . 1) (b . 2) (c . 3))
    (candy:match-left '(a b c) '(1 2 3)))

  ;; ... consumes multiple
  (test-equal
    '((a . 1) (b . (2 3 4)) (c . 5))
    (candy:match-left '(a b ... c) '(1 2 3 4 5)))

  ;; ... consumes zero
  (test-equal
    '((a 1) (b . 2))
    (candy:match-left '(a ... b) '(1 2)))

  ;; **1 consumes multiple
  (test-equal
    '((a . 1) (b . (2 3 4)) (c . 5))
    (candy:match-left '(a b **1 c) '(1 2 3 4 5)))

  ;; only ...
  (test-equal
    '((a . (1 2 3)))
    (candy:match-left '(a ...) '(1 2 3)))

  ;; only **1
  (test-equal
    '((a . (1)))
    (candy:match-left '(a **1) '(1)))

  ;; B1/B3 (2026-11-03): a ZERO-consumed elastic segment binds EMPTY --
  ;; it must not steal the previous argument's binding (trailing case)
  ;; nor vanish from the bindings entirely (mid-list case)
  (test-equal
    '((b) (a . 1))
    (candy:match-left '(a b ...) '(1)))
  (test-equal
    '((b) (a . 1) (c . 2))
    (candy:match-left '(a b ... c) '(1 2)))
  ;greedy consumption is untouched
  (test-equal
    '((a . 1) (b 2 3))
    (candy:match-left '(a b ...) '(1 2 3)))
  ;apply's signature shape: the canonical (apply f lst) idiom has the
  ;mid-list ... consume ZERO arguments and must match (was #f before
  ;the B1/B3 fix -- every 2-argument apply call site was untypeable)
  (test-equal #t
    (candy:matchable?
      '((something? <- (inner:list? something?)) something? ... (inner:list? something? ...))
      '(f (1 2))))
  ;2026-11-04: a single elastic STAR segment consumes ZERO arguments
  ;-- '(a ...) vs '() must match (was the single-elastic-segment end-
  ;zone blind spot: every zero-argument call of a STAR-variadic
  ;builtin was untypeable). **1 stays one-or-more. A MANDATORY head
  ;segment still requires its argument ('(a b ...) vs '() is #f).
  (test-equal #t (candy:matchable? '(a ...) '()))
  (test-equal #f (candy:matchable? '(a **1) '()))
  (test-equal #f (candy:matchable? '(a b ...) '()))
  (test-equal '((a)) (candy:match-left '(a ...) '()))
  (test-equal '((b) (a . 1)) (candy:match-left '(a b ...) '(1)))
(test-end)

(test-begin "candy:match-left-if-possible")
  (for-each
    (lambda (case)
      (test-equal
        (candy:match-left (car case) (cadr case))
        (candy:match-left-if-possible (car case) (cadr case))))
    '(((a b c) (1 2 3))
      ((a b ... c) (1 2 3 4 5))
      ((a b ... c) (1 2))
      ((a b ...) (1))
      ((a b **1 c) (1 2 3 4 5))
      ((a ...) ())))
  (test-equal '() (candy:match-left-if-possible '() '()))
  (test-equal #f (candy:match-left-if-possible '(a b) '(1)))
  (test-equal #f (candy:match-left-if-possible '(a **1) '()))
  (test-equal #f (candy:match-left-if-possible '(a ... b ...) '(1 2)))
(test-end)

;; ---------------------------------------------------------------------------
;; D. candy:match-right
;; ---------------------------------------------------------------------------
(test-begin "candy:match-right")
  ;; simple case: right side is plain, so each right segment maps to one left type
  (let ([result (candy:match-right '(a b c) '(1 2 3))])
    (test-equal #t (list? result))
    (test-equal 3 (length result))
    (test-equal 'a (caar result))
    (test-equal '1 (cdar result)))

  ;; with repeat: right side stays plain, left side is aggregated in the pair
  (let ([result (candy:match-right '(a b ... c) '(1 2 3 4 5))])
    (test-equal #t (list? result))
    (test-equal 5 (length result)))
(test-end)

;; ---------------------------------------------------------------------------
;; E. segment record type
;; ---------------------------------------------------------------------------
(test-begin "segment record")
  ;; segment accessors directly through make-segment
  (let ([seg (make-segment 'a '())])
    (test-equal 'a (segment-type seg))
    (test-equal '() (segment-tail seg))
    (test-equal #t (segment? seg)))

  (let ([seg (make-segment 'a '**1)])
    (test-equal 'a (segment-type seg))
    (test-equal '**1 (segment-tail seg))
    (test-equal #t (segment? seg)))

  (let ([seg (make-segment 'b '())])
    (test-equal 'b (segment-type seg))
    (test-equal '() (segment-tail seg)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
