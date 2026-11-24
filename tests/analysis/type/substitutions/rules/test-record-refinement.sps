#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022-NOW WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (chezscheme)
  (srfi :64 testing)

  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system index-node)
  (scheme-langserver virtual-file-system document)

  (scheme-langserver util test)

  (scheme-langserver analysis workspace)
  (scheme-langserver analysis identifier reference)
  (scheme-langserver analysis type substitutions generator)
  (scheme-langserver analysis type domain-specific-language inner-type-checker)
  (scheme-langserver analysis type semantic-subtyping semtype))

(define fixture
  (string-append (current-directory) "/tests/resources/workspace-fixtures/record-type"))
(define workspace (init-workspace fixture 'txt 'r6rs #f #f))
(define target-file-node
  (walk-file (workspace-file-node workspace) (string-append fixture "/point.scm.txt")))
(define target-document (file-node-document target-file-node))
(define root-index-node (car (document-index-node-list target-document)))
(construct-substitutions-for target-document)

(define (reference name)
  (car (find-available-references-for target-document root-index-node name)))
(define (single-type name)
  (let ([types (identifier-reference-type-expressions (reference name))])
    (test-equal 1 (length types))
    (car types)))
(define (predicate-symbol? symbol)
  (lambda (value)
    (and (identifier-reference? value)
      (eq? symbol (identifier-reference-identifier value)))))

(test-begin "record fields are refined from local constructor calls")
  (let* ([constructor (single-type 'make-point)]
      [return (inner:lambda-return constructor)]
      [parameters (inner:list-content (inner:lambda-param constructor))]
      [getter (single-type 'point-x)]
      [setter (single-type 'point-x-set!)])
    (test-assert (identifier-reference? return))
    (test-equal 'point? (identifier-reference-identifier return))
    (test-equal 1 (length parameters))
    (test-assert (find (predicate-symbol? 'fixnum?) parameters))
    (test-assert (find (predicate-symbol? 'fixnum?) (list (inner:lambda-return getter))))
    (test-assert
      (find (predicate-symbol? 'fixnum?)
        (list (cadr (inner:list-content (inner:lambda-param setter)))))))
(test-end)

(test-begin "record parent fields and nominal subtyping")
  (let* ([constructor (single-type 'make-colored-point)]
      [return (inner:lambda-return constructor)]
      [parameters (inner:list-content (inner:lambda-param constructor))]
      [parent-getter (single-type 'point-x)]
      [parent-domain (car (inner:list-content (inner:lambda-param parent-getter)))]
      [color-getter (single-type 'colored-point-color)])
    (test-assert (identifier-reference? return))
    (test-equal 'colored-point? (identifier-reference-identifier return))
    (test-equal 2 (length parameters))
    (test-assert (find (predicate-symbol? 'fixnum?) (list (car parameters))))
    (test-assert (find (predicate-symbol? 'string?) (list (cadr parameters))))
    (test-assert (find (predicate-symbol? 'string?) (list (inner:lambda-return color-getter))))
    (test-assert (sem:subtype? (sem:convert return) (sem:convert parent-domain)))
    (test-equal #f (sem:subtype? (sem:convert parent-domain) (sem:convert return)))
    (test-assert
      (sem:is-empty?
        (sem:intersect (sem:convert return) (sem:convert 'string?)))))
(test-end)

(test-begin "unrelated record predications are disjoint")
  (let* ([point-type (inner:lambda-return (single-type 'make-point))]
      [sample-type
        (inner:lambda-return
          (car (identifier-reference-type-expressions (reference 'make-sample))))])
    (test-assert
      (sem:is-empty?
        (sem:intersect (sem:convert point-type) (sem:convert sample-type)))))
(test-end)

(test-begin "record field candidates become bounded signature alternatives")
  (let ([constructor-types (identifier-reference-type-expressions (reference 'make-sample))]
      [getter-types (identifier-reference-type-expressions (reference 'sample-value))])
    (test-equal 2 (length constructor-types))
    (test-equal 2 (length getter-types))
    (test-assert
      (find
        (lambda (arrow)
          (find (predicate-symbol? 'fixnum?)
            (inner:list-content (inner:lambda-param arrow))))
        constructor-types))
    (test-assert
      (find
        (lambda (arrow)
          (find (predicate-symbol? 'string?)
            (inner:list-content (inner:lambda-param arrow))))
        constructor-types)))
(test-end)

(test-begin "custom protocols keep constructor domains conservative")
  (let* ([constructor (single-type 'make-custom)]
      [return (inner:lambda-return constructor)]
      [parameters (inner:list-content (inner:lambda-param constructor))]
      [getter (single-type 'custom-value)])
    (test-assert (identifier-reference? return))
    (test-equal 'custom? (identifier-reference-identifier return))
    (test-equal '(something? ...) parameters)
    (test-equal 'something? (inner:lambda-return getter)))
(test-end)

(test-begin "record type expressions are replaced on reanalysis")
  (construct-substitutions-for target-document)
  (test-equal 1
    (length (identifier-reference-type-expressions (reference 'make-point))))
  (test-equal 1
    (length (identifier-reference-type-expressions (reference 'point-x))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
