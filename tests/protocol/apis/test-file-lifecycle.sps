#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Copyright (c) 2022-NOW WANG Zheng
;; SPDX-License-Identifier: MIT
#!r6rs

(import
  (rnrs (6))
  (chezscheme)
  (srfi :64 testing)
  (scheme-langserver analysis workspace)
  (scheme-langserver analysis identifier reference)
  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system document)
  (scheme-langserver virtual-file-system index-node)
  (scheme-langserver protocol apis file-change-notification)
  (scheme-langserver protocol apis document-sync)
  (scheme-langserver protocol apis completion)
  (scheme-langserver util path)
  (scheme-langserver util association))

(test-begin "file lifecycle: create -> open -> change -> complete -> close -> delete")
  (let* ([root (current-directory)]
      [tmp-dir (string-append root "/tests/resources/tmp-lifecycle")]
      [file-path (string-append tmp-dir "/lifecycle.scm")]
      [uri (path->uri file-path)]
      [cleanup
        (lambda ()
          (system (string-append "rm -rf " tmp-dir)))]
      [_ (begin (cleanup) 'ok)]
      [workspace (init-workspace root 'akku 'r6rs #f #f)]
      [initial-text "(define lifecycle-answer 42)\n(lifecycle-ans"])
    (dynamic-wind
      (lambda () (cleanup) (mkdir tmp-dir))
      (lambda ()
        ;; 1. write initial text to disk
        (let ([p (open-file-output-port file-path (file-options replace) 'block (make-transcoder (utf-8-codec)))])
          (put-string p initial-text)
          (close-port p))

        ;; 2. did-create: workspace discovers the new file
        (did-create workspace (make-alist 'files (vector (make-alist 'uri uri))))
        (test-assert "file visible after did-create"
          (not (null? (walk-file (workspace-file-node workspace) file-path))))

        ;; 3. did-open: load document
        (did-open workspace (make-alist 'textDocument
                         (make-alist 'uri uri 'languageId "scheme" 'version 1 'text initial-text)))
        (let ([doc (file-node-document (walk-file (workspace-file-node workspace) file-path))])
          (test-equal "text loaded after did-open" initial-text (document-text doc))

          ;; 4. completion at line 1 character 13 (inside "lifecycle-ans")
          (let ([result (completion workspace
                          (make-alist 'textDocument (make-alist 'uri uri)
                              'position (make-alist 'line 1 'character 13)))])
            (test-assert "completion returns vector" (vector? result))
            (test-assert "completion includes 'lifecycle-answer'"
              (find (lambda (item)
                      (and (list? item) (equal? "lifecycle-answer" (assq-ref item 'label))))
                (vector->list result))))

          ;; 5. did-change: append "wer)" to complete the identifier
          (did-change workspace (make-alist 'textDocument (make-alist 'uri uri 'version 2)
                              'contentChanges (vector
                                (make-alist 'range
                                  (make-alist 'start (make-alist 'line 1 'character 14)
                                    'end (make-alist 'line 1 'character 14))
                                  'text "wer)"))))
          (test-equal "text updated after did-change"
            "(define lifecycle-answer 42)\n(lifecycle-answer)"
            (document-text (file-node-document (walk-file (workspace-file-node workspace) file-path))))

          ;; 6. did-close
          (did-close workspace (make-alist 'textDocument (make-alist 'uri uri))))

        ;; 7. delete from disk
        (delete-file file-path)

        ;; 8. did-delete: remove from workspace
        (did-delete workspace (make-alist 'files (vector (make-alist 'uri uri))))
        (test-assert "file removed after did-delete"
          (null? (walk-file (workspace-file-node workspace) file-path))))
      cleanup))
(test-end)

(define (write-text path text)
  (let ([port (open-file-output-port path (file-options replace) 'block (make-transcoder (utf-8-codec)))])
    (put-string port text)
    (close-port port)))

(define (library-not-found? diagnose library-name)
  (and (>= (length diagnose) 4)
    (string=? (string-append "Fail to find library: " library-name) (list-ref diagnose 3))))

(test-begin "did-open incrementally attaches a disk-backed file and refreshes consumers")
  (let* ([root (current-directory)]
      [tmp-dir (string-append root "/tests/resources/tmp-open-unknown")]
      [consumer-path (string-append tmp-dir "/consumer.scm")]
      [library-path (string-append tmp-dir "/new-library.scm")]
      [unrelated-path (string-append tmp-dir "/unrelated.scm")]
      [missing-path (string-append tmp-dir "/client-only.scm")]
      [cleanup (lambda () (system (string-append "rm -rf " tmp-dir)))]
      [consumer-text
        "(library (fixtures open-unknown consumer)\n  (export consume)\n  (import (rnrs) (fixtures open-unknown new))\n  (define (consume) new-answer))\n"]
      [disk-library-text
        "(library (fixtures open-unknown new)\n  (export new-answer)\n  (import (rnrs))\n  (define new-answer 41))\n"]
      [client-library-text
        "(library (fixtures open-unknown new)\n  (export new-answer)\n  (import (rnrs))\n  (define new-answer 42))\n"]
      [unrelated-text
        "(library (fixtures open-unknown unrelated)\n  (export unrelated)\n  (import (rnrs))\n  (define unrelated 1))\n"])
    (dynamic-wind
      (lambda () (cleanup) (mkdir tmp-dir))
      (lambda ()
        (write-text consumer-path consumer-text)
        (write-text unrelated-path unrelated-text)
        (let* ([workspace (init-workspace tmp-dir 'scheme 'r6rs #f #f)]
            [old-root (workspace-file-node workspace)]
            [old-libraries (workspace-library-node workspace)]
            [old-linkage (workspace-file-linkage workspace)]
            [unrelated-document
              (file-node-document (walk-file old-root unrelated-path))])
          (write-text library-path disk-library-text)
          (did-open workspace
            (make-alist 'textDocument
              (make-alist 'uri (path->uri library-path) 'languageId "scheme" 'version 1 'text client-library-text)))
          (let ([new-file (walk-file (workspace-file-node workspace) library-path)])
            (test-assert "unknown disk file is attached" (file-node? new-file))
            (when (file-node? new-file)
              (test-equal "client text wins over disk text"
                client-library-text
                (document-text (file-node-document new-file)))))
          (test-assert "file tree is preserved" (eq? old-root (workspace-file-node workspace)))
          (test-assert "library tree is preserved" (eq? old-libraries (workspace-library-node workspace)))
          (test-assert "linkage is preserved" (eq? old-linkage (workspace-file-linkage workspace)))
          (test-assert "unrelated document is preserved"
            (eq? unrelated-document
              (file-node-document (walk-file (workspace-file-node workspace) unrelated-path))))
          (let* ([consumer-document
                   (file-node-document (walk-file (workspace-file-node workspace) consumer-path))]
              [consumer-root (car (document-index-node-list consumer-document))]
              [consumer-references (index-node-references-import-in-this-node consumer-root)])
            (test-equal "consumer library-not-found diagnostic is cleared"
              #f
              (find
                (lambda (diagnose) (library-not-found? diagnose "(fixtures open-unknown new)"))
                (document-diagnoses consumer-document)))
            (test-assert "consumer resolves the new export"
              (find
                (lambda (reference) (eq? 'new-answer (identifier-reference-identifier reference)))
                consumer-references)))
          (let ([current-root (workspace-file-node workspace)]
              [current-libraries (workspace-library-node workspace)]
              [current-linkage (workspace-file-linkage workspace)])
            (did-open workspace
              (make-alist 'textDocument
                (make-alist 'uri (path->uri missing-path) 'languageId "scheme" 'version 1 'text "(define client-only 1)\n")))
            (test-assert "missing file preserves file tree" (eq? current-root (workspace-file-node workspace)))
            (test-assert "missing file preserves library tree" (eq? current-libraries (workspace-library-node workspace)))
            (test-assert "missing file preserves linkage" (eq? current-linkage (workspace-file-linkage workspace)))
            (test-assert "did-open registers the unsaved buffer from the client text"
              (file-node?
                (walk-file (workspace-file-node workspace) missing-path)))
            (test-equal "the registered document carries the client text"
              "(define client-only 1)\n"
              (document-text
                (file-node-document (walk-file (workspace-file-node workspace) missing-path)))))))
      cleanup))
(test-end)

(exit (if (zero? (test-runner-fail-count (test-runner-get))) 0 1))
