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

(test-begin "path->uri resolves and normalizes relative paths")
  (test-equal (string-append "file://" (current-directory) "/tests/example.ss")
    (path->uri "tests/example.ss"))
  (test-equal (string-append "file://" (current-directory) "/tests/example.ss")
    (path->uri "./tests//resources/../example.ss"))
  (test-equal (string-append "file://" (current-directory))
    (path->uri ""))
  (test-equal (string-append "file://" (path-parent (current-directory)) "/example.ss")
    (path->uri "../example.ss"))
(test-end)

(test-begin "path URI escaping round trip")
  (let ([path "/tmp/a%?;=.scm"])
    (test-equal "file:///tmp/a%25%3F%3B%3D.scm" (path->uri path))
    (test-equal path (uri->path (path->uri path))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
