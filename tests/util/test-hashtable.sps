#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)
  (scheme-langserver util hashtable))

(test-begin "alist and hashtable conversions")
  (let* ([items '((a . 1) (b . 2))]
      [table (alist->hashtable items symbol-hash eq?)])
    (test-equal 1 (hashtable-ref table 'a #f))
    (test-equal 2 (hashtable-ref table 'b #f))
    (let ([round-trip (hashtable->alist table)])
      (test-equal 2 (length round-trip))
      (test-equal 1 (cdr (assoc 'a round-trip)))
      (test-equal 2 (cdr (assoc 'b round-trip)))))

  (let* ([items '(("alpha" . 10) ("beta" . 20))]
      [table (alist->hashtable items string-hash equal?)])
    (test-equal 10 (hashtable-ref table "alpha" #f))
    (test-equal 20 (hashtable-ref table "beta" #f))
    (test-equal '()
      (hashtable->alist (alist->hashtable '() string-hash equal?))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
