#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)
  (only (srfi :13 strings) string-suffix?)
  (scheme-langserver util path))

(test-begin "collect-file-paths traverses directories and applies the predicate")
  (let* ([root (string-append (current-directory) "/tests/resources/workspace-fixtures/simple-lib")]
      [main (string-append root "/main.scm.txt")]
      [math (string-append root "/math.scm.txt")]
      [nested (string-append root "/sub/.gitkeep")]
      [txt-paths (collect-file-paths root (lambda (path) (string-suffix? ".txt" path)))]
      [all-paths (collect-file-paths root (lambda (_) #t))])
    (test-equal 2 (length txt-paths))
    (test-assert (member main txt-paths))
    (test-assert (member math txt-paths))
    (test-assert (member nested all-paths))
    (test-equal #f (member nested txt-paths)))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
