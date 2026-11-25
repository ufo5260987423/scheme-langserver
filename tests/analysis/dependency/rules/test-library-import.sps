#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import 
  (rnrs (6)) 
  (srfi :64 testing) 
  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system document)

  (scheme-langserver analysis dependency rules library-import)
  (scheme-langserver analysis dependency rules library-import-r7rs)
  (scheme-langserver analysis workspace))

(test-begin "library-import-process")
  (let* ([root-file-node (init-virtual-file-system "./util/io.sls" '() (lambda (fuzzy) #t))]
      [root-index-node (car (document-index-node-list (file-node-document root-file-node)))])
    (test-equal '(rnrs) (car (library-import-process root-index-node))))
(test-end)

(test-begin "library-import-process alias")
  (let* ([root-file-node (init-virtual-file-system "./tests/resources/workspace-fixtures/import-test/consumer-alias.scm.txt" '() (lambda (fuzzy) #t))]
      [root-index-node (car (document-index-node-list (file-node-document root-file-node)))])
    (test-equal '((rnrs) (fixtures import-test lib)) (library-import-process root-index-node)))
(test-end)

(test-begin "library-import-process for ss")
  (let* ([root-file-node (init-virtual-file-system "./run.ss" '() (lambda (fuzzy) #t))]
      [root-index-nodes (document-index-node-list (file-node-document root-file-node))])
    (test-equal '((chezscheme) (srfi :37 args-fold) (scheme-langserver) (scheme-langserver analysis top-environment)) (car (map library-import-process root-index-nodes))))
(test-end)

(test-begin "library-import-process for r7rs liii")
  (let* ([root-file-node (init-virtual-file-system "./tests/resources/r7rs/liii/rich-vector.scm.txt" '() (lambda (fuzzy) #t) 'r7rs)]
      [root-index-nodes (document-index-node-list (file-node-document root-file-node))])
    (test-equal '((liii string) (liii hash-table) (liii sort) (liii list) (liii vector) (liii oop) (srfi srfi-8)) (car (map library-import-process-r7rs root-index-nodes))))
(test-end)

(test-begin "library-import-process for r7rs srfi")
  (let* ([root-file-node (init-virtual-file-system "./tests/resources/r7rs/srfi/sicp.scm.txt" '() (lambda (fuzzy) #t) 'r7rs)]
      [root-index-nodes (document-index-node-list (file-node-document root-file-node))])
    (test-equal '((srfi srfi-216)) (car (map library-import-process-r7rs root-index-nodes))))
(test-end)

(test-begin "library-import-process for s7")
  (let* ([root-file-node (init-virtual-file-system "./tests/resources/r7rs/srfi/sicp.scm.txt" '() (lambda (fuzzy) #t) 's7)]
      [root-index-nodes (document-index-node-list (file-node-document root-file-node))])
    (test-equal '((srfi srfi-216)) (car (map library-import-process-r7rs root-index-nodes))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
