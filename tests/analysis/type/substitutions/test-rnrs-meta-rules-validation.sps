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

(define (rules-named name)
  (filter (lambda (rule) (eq? name (car rule))) well-formed-rules))

(define (arity-accepted? rule argument-count)
  (let* ([type (construct-type-expression-with-meta (cadr rule))]
      [parameters (and (inner:lambda? type) (inner:lambda-param type))])
    (and (inner:list? parameters)
      (candy:matchable?
        (inner:list-content parameters)
        (make-list argument-count 'something?)))))

(define (accepts-arity? name argument-count)
  (and (find (lambda (rule) (arity-accepted? rule argument-count)) (rules-named name)) #t))

(test-begin "rnrs meta-rule arity boundaries")
  (for-each
    (lambda (name)
      (test-equal (list name 'zero) #t (accepts-arity? name 0))
      (test-equal (list name 'one) #t (accepts-arity? name 1))
      (test-equal (list name 'many) #t (accepts-arity? name 5)))
    '(+ *))
  (for-each
    (lambda (name)
      (test-equal (list name 'zero) #f (accepts-arity? name 0))
      (test-equal (list name 'one) #t (accepts-arity? name 1))
      (test-equal (list name 'many) #t (accepts-arity? name 5)))
    '(- / max min))
  (for-each
    (lambda (name)
      (test-equal (list name 'one) #f (accepts-arity? name 1))
      (test-equal (list name 'two) #t (accepts-arity? name 2))
      (test-equal (list name 'many) #t (accepts-arity? name 5)))
    '(= < <= > >= char=? char<? char<=? char>? char>=? string=? string<?))
  (for-each
    (lambda (name)
      (test-equal (list name 'procedure-only) #f (accepts-arity? name 1))
      (test-equal (list name 'one-list) #t (accepts-arity? name 2))
      (test-equal (list name 'many-lists) #t (accepts-arity? name 5)))
    '(map for-each))
(test-end)

(test-begin "rnrs meta-rule corrected semantic signatures")
  (test-assert
    (find
      (lambda (rule)
        (equal? (cadr rule) '(char? <- (inner:list? input-port?))))
      (rules-named 'read-char)))
  (test-equal '()
    (filter
      (lambda (rule)
        (equal? (cadr rule) '(char? <- (inner:list? textual-output-port?))))
      (rules-named 'read-char)))
  (test-assert
    (find
      (lambda (rule) (equal? (cadr rule) '(inner:void? <- (inner:list?))))
      (rules-named 'flush-output-port)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
