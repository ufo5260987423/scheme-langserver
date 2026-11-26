#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2026 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)
  (scheme-langserver util time))

(test-begin "current-time-ms")
  (let ([start (current-time-ms)])
    (test-assert (and (integer? start) (exact? start)))
    (test-assert (<= start (current-time-ms))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
