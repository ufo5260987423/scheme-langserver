#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)

  (scheme-langserver analysis identifier meta)
  (scheme-langserver analysis type substitutions rnrs-meta-rules)
  (scheme-langserver analysis type domain-specific-language inner-type-checker)
  (scheme-langserver analysis type domain-specific-language syntax-candy))

(define (well-formed-entry? rule)
  (and (list? rule) (= (length rule) 2) (symbol? (car rule))))

(define (valid-repetition? expression)
  (if (list? expression)
    (and
      (if (and (not (null? expression)) (memq (car expression) '(inner:list? inner:vector?)))
        (candy:segmentable? (cdr expression))
        (candy:segmentable? expression))
      (andmap valid-repetition? expression))
    #t))

(define (unsupported-sentinel? expression)
  (cond
    [(memq expression '(anything? unknown?)) #t]
    [(pair? expression)
      (or (unsupported-sentinel? (car expression))
        (unsupported-sentinel? (cdr expression)))]
    [else #f]))

(define (duplicate-rules rules)
  (let ([seen (make-hashtable equal-hash equal?)])
    (filter
      (lambda (rule)
        (if (hashtable-ref seen rule #f)
          #t
          (begin
            (hashtable-set! seen rule #t)
            #f)))
      rules)))

(define well-formed-rules (filter well-formed-entry? rnrs-chez-rules))
(define resolved-rules
  (map
    (lambda (rule)
      (cons rule (construct-type-expression-with-meta (cadr rule))))
    well-formed-rules))

(test-begin "rnrs meta-rule entry shapes")
  (test-equal '() (filter (lambda (rule) (not (well-formed-entry? rule))) rnrs-chez-rules))
  (test-equal '() (duplicate-rules rnrs-chez-rules))
(test-end)

(test-begin "rnrs meta-rule DSL expressions")
  (test-equal '()
    (filter
      (lambda (rule) (not (valid-repetition? (cadr rule))))
      well-formed-rules))
  (test-equal '()
    (filter
      (lambda (rule) (unsupported-sentinel? (cadr rule)))
      well-formed-rules))
  (test-equal '()
    (map car
      (filter
        (lambda (resolved) (not (inner:trivial? (cdr resolved))))
        resolved-rules)))
(test-end)

(test-begin "repetition validation rejects malformed templates")
  (test-equal #f (valid-repetition? '(inner:list? ... number?)))
  (test-equal #f (valid-repetition? '(inner:list? number? ... ...)))
  (test-equal #f (valid-repetition? '(inner:list? number? ... string? ...)))
  (test-equal #t (valid-repetition? '(inner:list? number? ...)))
  (test-equal #t (valid-repetition? '(inner:list? number? **1)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
