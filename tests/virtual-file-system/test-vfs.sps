#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022 WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import 
  (chezscheme)
  (rnrs (6))
  (srfi :64 testing)
  (scheme-langserver util test)
  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system document)
  (scheme-langserver virtual-file-system library-node)
  (scheme-langserver analysis package-manager akku)
  (scheme-langserver analysis workspace))

;; from test-document.sps
(test-begin "walk-file for .scm and find document")
  (let* ([target-path (string-append (current-directory) "/.akku/lib/srfi/%3a13")]
      [root-file-node (init-virtual-file-system target-path '() (generate-akku-acceptable-file-filter (string-append (current-directory) "/.akku/list")))]
      [target-file-node (walk-file root-file-node (string-append target-path "/srfi-13.scm"))])
    (test-assert (not (null? target-file-node)))
    (test-equal #f (null? (document-index-node-list (file-node-document target-file-node)))))
(test-end)

;; from test-file-node.sps
(test-begin "walk-file")
  (let* ([root-file-node (init-virtual-file-system "./util/" '() (generate-akku-acceptable-file-filter (string-append (current-directory) "/.akku/list")))])
    (test-equal "io.sls" (file-node-name (walk-file root-file-node "./util/io.sls"))))
(test-end)

;; from test-index-node.sps
(test-begin "pick-index-node")
  (let* ([workspace (init-workspace (string-append (current-directory) "/protocol") '() #f #f)]
      [root-file-node (workspace-file-node workspace)]
      [root-library-node (workspace-library-node workspace)]
      [target-file-node (walk-file root-file-node (string-append (current-directory) "/protocol/request.sls"))]
      [document (file-node-document target-file-node)]
      [index-node-list (document-index-node-list document)]
      [root-index-node (car index-node-list)]
      [index-node (find-define-with-params root-index-node 'read-message)])
    (test-equal #f (null? index-node)))
(test-end)

;; from test-library-node.sps
(test-begin "walk-library")
  (let* ([root-file-node (init-virtual-file-system "./util/" '() (generate-akku-acceptable-file-filter (string-append (current-directory) "/.akku/list")))]
      [root-library-node (init-library-node root-file-node)])
    (test-equal "io.sls"
      (file-node-name (car (library-node-file-nodes 
        (walk-library 
          '(scheme-langserver util io) 
          root-library-node))))))
(test-end)

(test-begin "delete-library-node-from-tree removes only empty non-root nodes")
  (let* ([empty-parent (make-library-node 'empty-parent '() '() '())]
      [empty-child (make-library-node 'empty-child empty-parent '() '())]
      [file-parent (make-library-node 'file-parent '() '() '())]
      [file-child (make-library-node 'file-child file-parent '() '(placeholder))]
      [branch-parent (make-library-node 'branch-parent '() '() '())]
      [branch-child (make-library-node 'branch-child branch-parent '() '())]
      [grandchild (make-library-node 'grandchild branch-child '() '())]
      [root (make-library-node 'root '() '() '())])
    (library-node-children-set! empty-parent (list empty-child))
    (library-node-children-set! file-parent (list file-child))
    (library-node-children-set! branch-parent (list branch-child))
    (library-node-children-set! branch-child (list grandchild))
    (delete-library-node-from-tree empty-child)
    (test-equal '() (library-node-children empty-parent))
    (delete-library-node-from-tree file-child)
    (test-equal (list file-child) (library-node-children file-parent))
    (delete-library-node-from-tree branch-child)
    (test-equal (list branch-child) (library-node-children branch-parent))
    (delete-library-node-from-tree root)
    (test-assert #t))
(test-end)

(test-begin "file-node-collect-mtimes")
  (let* ([root (init-virtual-file-system "./util/" '()
          (generate-akku-acceptable-file-filter (string-append (current-directory) "/.akku/list")))]
      [path "./util/io.sls"]
      [entry (assoc path (file-node-collect-mtimes root))]
      [disk-mtime (file-modification-time path)])
    (test-assert entry)
    (test-equal (time-second disk-mtime) (cadr entry))
    (test-equal (time-nanosecond disk-mtime) (cddr entry))
    (test-equal '()
      (file-node-collect-mtimes
        (make-file-node "tests/resources/workspace-fixtures/no-such-file" "no-such-file" '() #f '() '()))))
(test-end)

(test-begin "file-node-path->node-ht indexes every leaf")
  (let* ([root (make-file-node "root" "root" '() #t '() '())]
      [child (make-file-node "root/child" "child" root #f '() '())])
    (file-node-children-set! root (list child))
    (let ([table (file-node-path->node-ht root)])
      (test-equal child (hashtable-ref table "root/child" #f))
      (test-equal 'missing (hashtable-ref table "missing" 'missing)))
    (let ([table (file-node-path->node-ht child)])
      (test-equal child (hashtable-ref table "root/child" #f))))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
