#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)

  (scheme-langserver analysis identifier meta)
  (scheme-langserver analysis type domain-specific-language interpreter)
  (scheme-langserver analysis type semantic-subtyping semtype))

(define source-samples
  '(fixnum? integer? number? string?
    (inner:pair? fixnum? string?)
    (inner:pair? number? string?)
    (inner:list? fixnum?)
    (inner:list? number?)
    (inner:vector? fixnum?)
    (inner:vector? number?)))

(define samples (map construct-type-expression-with-meta source-samples))
(define comparable-pairs
  (filter
    (lambda (pair) (and (sem:convert (car pair)) (sem:convert (cdr pair))))
    (apply append
      (map
        (lambda (left)
          (map (lambda (right) (cons left right)) samples))
        samples))))

(test-begin "production DSL and Semtype differential relations")
  (test-equal 100 (length comparable-pairs))
  (for-each
    (lambda (pair)
      (let ([left (car pair)] [right (cdr pair)])
        (test-equal
          (sem:subtype? (sem:convert left) (sem:convert right))
          (type:->? left right))))
    comparable-pairs)
(test-end)

(test-begin "production arrow relations use Semtype contravariance")
  (let ([number-domain
          (construct-type-expression-with-meta '(number? <- (inner:list? number?)))]
      [fixnum-domain
          (construct-type-expression-with-meta '(number? <- (inner:list? fixnum?)))])
    (test-assert (sem:convert number-domain))
    (test-equal #t (type:->? number-domain fixnum-domain))
    (test-equal #f (type:->? fixnum-domain number-domain)))
  (let ([number-domain
          (construct-type-expression-with-meta '(number? <- (inner:list? number? ...)))]
      [fixnum-domain
          (construct-type-expression-with-meta '(number? <- (inner:list? fixnum? ...)))])
    (test-equal #t (type:->? number-domain fixnum-domain))
    (test-equal #f (type:->? fixnum-domain number-domain)))
(test-end)

(test-begin "heterogeneous positional lists share Semtype relations")
  (let ([heterogeneous
          (construct-type-expression-with-meta '(inner:list? fixnum? string?))]
      [wider
          (construct-type-expression-with-meta '(inner:list? number? string?))]
      [disjoint
          (construct-type-expression-with-meta '(inner:list? string? string?))])
    (test-assert (sem:convert heterogeneous))
    (test-equal #t (sem:subtype? (sem:convert heterogeneous) (sem:convert wider)))
    (test-equal #f (sem:subtype? (sem:convert heterogeneous) (sem:convert disjoint)))
    (test-equal #t (type:->? heterogeneous wider))
    (test-equal #f (type:->? heterogeneous disjoint)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
