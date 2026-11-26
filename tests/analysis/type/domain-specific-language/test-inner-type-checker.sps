#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)
  (scheme-langserver analysis type domain-specific-language inner-type-checker)
  (scheme-langserver analysis type domain-specific-language interpreter)
  (scheme-langserver analysis identifier meta)
  (scheme-langserver util contain))

(test-begin "inner:checkers")
  (test-equal #t (inner:list? '(inner:list?)))
  (test-equal #f (inner:trivial? '(inner:list? list?)))
  (test-equal #f (inner:trivial? '(inner:pair? )))
  (test-equal #t (inner:trivial? (construct-type-expression-with-meta 'number?)))
  (test-equal #t (inner:trivial? (construct-type-expression-with-meta '(inner:pair? number? number?))))
  (test-equal #t (inner:list? (construct-type-expression-with-meta '(inner:list? number? **1))))
  (test-equal #t (inner:list? (construct-type-expression-with-meta '(inner:list? number? ...))))
  (test-equal #t (inner:list? (construct-type-expression-with-meta '(inner:list? number? ... string? ...))))
  (test-equal #t (inner:list? (construct-type-expression-with-meta '(inner:list? number? **1 string? ...))))
  (test-equal #f (inner:trivial? (construct-type-expression-with-meta '(inner:pair? number?))))
  (test-equal #t (inner:lambda? (construct-type-expression-with-meta '(number? <- (inner:list? number? number?)))))
  (test-equal #t (inner:trivial? (construct-type-expression-with-meta '((number? <- (inner:list? number? number?)) number? number?))))
  (test-equal #t (inner:executable? (construct-type-expression-with-meta '((number? <- (inner:list? number? number?)) number? number?))))
  (test-equal #t
    (contain?
      (type:interpret-result-list (construct-type-expression-with-meta '((with (a b c) (inner:list? a b c)) number? number? number?)))
      (construct-type-expression-with-meta '(inner:list? number? number? number?))))
  ; car list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c **1))
              (with-equal? inner:list? a b))
            (inner:list? fixnum? number?))))
      (construct-type-expression-with-meta 'fixnum?)))
  ; cdr list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c **1 ))
              (with-equal? inner:list? a (with-append (inner:list?) c)))
            (inner:list? fixnum? number? fixnum?))))
      (construct-type-expression-with-meta '(inner:list? number? fixnum?))))
  ; cadr list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c d **1))
              (with-equal? inner:list? a c))
            (inner:list? fixnum? number? string? boolean?))))
      (construct-type-expression-with-meta 'number?)))
  ; caddr list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c d e **1))
              (with-equal? inner:list? a d))
            (inner:list? fixnum? number? string? boolean? symbol?))))
      (construct-type-expression-with-meta 'string?)))
  ; cadddr list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c d e f **1))
              (with-equal? inner:list? a e))
            (inner:list? fixnum? number? string? boolean? symbol? char?))))
      (construct-type-expression-with-meta 'boolean?)))
  ; caar list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c ...))
              (with-equal? inner:list? a
                ((with
                    ((d e f **1))
                    (with-equal? inner:list? d e))
                 b)))
            (inner:list? (inner:list? fixnum? number?) string?))))
      (construct-type-expression-with-meta 'fixnum?)))
  ; cdar list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c ...))
              (with-equal? inner:list? a
                ((with
                    ((d e f **1))
                    (with-equal? inner:list? d (with-append (inner:list?) f)))
                 b)))
            (inner:list? (inner:list? fixnum? number?) string?))))
      (construct-type-expression-with-meta '(inner:list? number?))))
  ; caaar list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c ...))
              (with-equal? inner:list? a
                ((with
                    ((d e f ...))
                    (with-equal? inner:list? d
                      ((with
                          ((g h i **1))
                          (with-equal? inner:list? g h))
                       e)))
                 b)))
            (inner:list? (inner:list? (inner:list? fixnum? number?) string?) boolean?))))
      (construct-type-expression-with-meta 'fixnum?)))
  ; cadar list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c ...))
              (with-equal? inner:list? a
                ((with
                    ((d e f ...))
                    (with-equal? inner:list? d
                      ((with
                          ((g h i ...))
                          (with-equal? inner:list? g h))
                       (with-append (inner:list?) f))))
                 b)))
            (inner:list? (inner:list? fixnum? number? string?) boolean?))))
      (construct-type-expression-with-meta 'number?)))
  ; cddar list?
  (test-equal #t
    (contain?
      (type:interpret-result-list
        (construct-type-expression-with-meta
          '((with
              ((a b c ...))
              (with-equal? inner:list? a
                ((with
                    ((d e f ...))
                    (with-equal? inner:list? d
                      ((with
                          ((g h i ...))
                          (with-equal? inner:list? g (with-append (inner:list?) i)))
                       (with-append (inner:list?) f))))
                 b)))
            (inner:list? (inner:list? fixnum? number? string?) boolean?))))
      (construct-type-expression-with-meta '(inner:list? string?))))
  (test-equal
    (inner:?->pair (construct-type-expression-with-meta '(inner:list? number? number?)))
    (construct-type-expression-with-meta '(inner:pair? number? (inner:list? number?))))
  ;2026-11-02: non-inner:list? 3-tuples pass through untouched --
  ;the old ufo-match pattern rewrote ANY >=3-element list and dropped
  ;its head, mangling (inner:pair? ...) types, (with ...) macros, and
  ;arrows (arrows got a dedicated exemption, see test-interpreter)
  (test-equal
    (inner:?->pair (construct-type-expression-with-meta '(inner:pair? number? number?)))
    (construct-type-expression-with-meta '(inner:pair? number? number?)))
(test-end)

(test-begin "nothing is a bottom type atom")
  (test-equal #t (inner:trivial? 'nothing?))
  (test-equal #t (inner:lambda? '(nothing? <- (inner:list?))))
  (test-equal #f (inner:macro-template? 'nothing?))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
