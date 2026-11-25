#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)
  (scheme-langserver analysis top-environment))

(test-begin "top-environment parsing and normalization")
  (test-equal 'r6rs default-top-environment)
  (test-equal 'r6rs (parse-top-environment "R6RS"))
  (test-equal 'r7rs (parse-top-environment "r7rs"))
  (test-equal 's7 (parse-top-environment "S7"))
  (test-equal 's7 (parse-top-environment "Goldfish"))
  (test-equal 'fluent (parse-top-environment "FLUENT"))
  (test-equal #f (parse-top-environment "unknown"))
  (test-equal #f (parse-top-environment 'r6rs))
  (test-equal 's7 (normalize-top-environment 'goldfish))
  (test-equal 'r7rs (normalize-top-environment "R7RS"))
  (test-assert (top-environment? 'fluent))
  (test-equal #f (top-environment? 'goldfish))
  (test-equal #f (top-environment? 'unknown))
  (test-assert
    (guard (exception [else #t])
      (normalize-top-environment 'unknown)
      #f))
(test-end)

(test-begin "top-environment properties")
  (test-equal '(chezscheme) (top-environment-meta-library 'r6rs))
  (test-equal '(scheme base) (top-environment-meta-library 'r7rs))
  (test-equal '(s7) (top-environment-meta-library 's7))
  (test-equal '(fluent) (top-environment-meta-library 'fluent))
  (test-equal 'library (top-environment-library-form 'r6rs))
  (test-equal 'library (top-environment-library-form 'fluent))
  (test-equal 'define-library (top-environment-library-form 'r7rs))
  (test-equal 'define-library (top-environment-library-form 's7))
  (test-equal #f (top-environment-r7rs-syntax? 'r6rs))
  (test-equal #t (top-environment-r7rs-syntax? 'r7rs))
  (test-equal #t (top-environment-r7rs-syntax? 's7))
  (test-equal #t (top-environment-r7rs-syntax? 'goldfish))
  (test-equal #f (top-environment-r7rs-syntax? 'fluent))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
