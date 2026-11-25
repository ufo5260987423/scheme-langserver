(library (scheme-langserver virtual-file-system file-node)
  (export 
    make-file-node
    file-node
    file-node?
    file-node-children-set!
    file-node-children
    file-node-folder?
    file-node-parent
    file-node-name
    file-node-path
    file-node-document-set!
    file-node-document
    file-node-collect-mtimes
    file-node-path->node-ht

    walk-file
    resolve-uri->file-node
    folder-or-scheme-file?
    search-end-with 
    scheme-file?
    scheme-file?/extensions)
  (import (chezscheme)
    (scheme-langserver util path)
    (only (srfi :13 strings) string-prefix? string-suffix?))

;;todo: add file change notify
(define-record-type file-node
  (nongenerative scheme-langserver-file-node)
  (fields
  ; https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#initialize
    (immutable path)
    (immutable name)
    (immutable parent)
    (immutable folder?)

    (mutable children)
    (mutable document)))

(define (file-node-path->node-ht root-file-node)
  (let ([table (make-hashtable string-hash equal?)])
    (let walk ([node root-file-node])
      (if (file-node-folder? node)
        (for-each walk (file-node-children node))
        (hashtable-set! table (file-node-path node) node)))
    table))

(define (file-node-collect-mtimes root-file-node)
  (let ([result '()])
    (let loop ([node root-file-node])
      (if (file-node-folder? node)
        (for-each loop (file-node-children node))
        (guard (e [else #f])
          (let* ([path (file-node-path node)]
              [mtime (file-modification-time path)])
            (set! result
              (cons (cons path (cons (time-second mtime) (time-nanosecond mtime))) result))))))
    result))

(define (walk-file node path)
  (if (equal? (file-node-path node) path)
    node
    (if (string-prefix? (file-node-path node) path)
      (let* ([result (map 
              (lambda (new-node) (walk-file new-node path)) 
              (file-node-children node))]
            [child (find (lambda (child-node) (not (null? child-node))) result)])
        (if child child '()))
      '())))

; Resolve a text-document URI to a file-node in the virtual file system.
; Tries uri->path first (handles percent-encoding), then falls back to
; stripping the "file://" prefix directly, which works around clients
; that send malformed URIs.
(define (resolve-uri->file-node root-file-node uri)
  (let ([pre-file-node (walk-file root-file-node (uri->path uri))])
    (if (not (null? pre-file-node))
      pre-file-node
      (let ([fallback-path 
              (if (uri-is-path? uri)
                (substring uri 7 (string-length uri))
                uri)])
        (walk-file root-file-node fallback-path)))))

(define (folder-or-scheme-file? path)
  (or (file-directory? path) (scheme-file? path)))

(define (scheme-file?/extensions path extensions)
  (and 
    (not (file-directory? path))
    (not 
      (equal? #f (find (lambda (suffix) (string-suffix? suffix path)) extensions)))))

(define (scheme-file? path)
  (scheme-file?/extensions path '(".sps" ".sls" ".scm" ".ss" ".sld")))

(define (search-end-with node suffix)
  (cond 
    [(file-node-folder? node) 
      (apply append (map (lambda (n) (search-end-with n suffix)) (file-node-children node)))]
    [(string-suffix? suffix (file-node-path node)) 
      `(,node)]
    [else '()]))
)