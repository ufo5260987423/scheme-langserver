(library (scheme-langserver util path)
    (export 
      path->uri 
      uri->path 
      uri-is-path? 
      uri->name
      path->name
      collect-file-paths)
    (import 
      (chezscheme)
      (only (chibi pathname) path-strip-directory path-resolve path-normalize)
      (only (srfi :13 strings) string-index string-prefix? string-suffix? string-drop-right string-contains)
      (srfi :14))

(define (private:path->uri-transformation path)
  (let ([token-vector (list->vector (string->list path))]
      [start-position (string-index path (list->char-set 
        '(#\% #\? #\;
          #\=)))])
    (if start-position
      (string-append 
        (substring path 0 start-position)
        "%"
        (format "~2,'0X" (char->integer (vector-ref token-vector start-position)))
        (if (< start-position (string-length path))
          (private:path->uri-transformation (substring path (+ 1 start-position) (string-length path)))
          ""))
      path)))

(define (path->uri path)
  (string-append
    "file://"
    (private:path->uri-transformation
      (if (path-absolute? path)
        path
        (path-normalize (path-resolve path (current-directory)))))))

(define (uri->path uri)
  (let* ([rest (substring uri (+ 3 (string-contains uri "://")) (string-length uri))]
      [?-position (string-contains rest "?")]
      [target (substring rest 0 (if ?-position ?-position (string-length rest)))]
      [end (string-length target)])
    (let loop ([position 0]
        [next-position (string-index target #\%)])
      (cond 
        [(>= position end) ""]
        [next-position 
          (string-append 
            (substring target position next-position)
            (string 
              (integer->char 
                (string->number 
                  (string-append "#x" 
                  (substring target (+ next-position 1) (+ next-position 3))))))
            (loop (+ next-position 3) (string-index target #\% (+ next-position 3))))]
        [else (substring target position end)]))))

(define (uri-is-path? str)
  (string-prefix? str "file://"))

(define (uri->name uri)
  (path->name (uri->path uri)))

(define (path->name path)
  (if (string-suffix? "/" path )
    (path-strip-directory (string-drop-right path 1))
    (path-strip-directory path)))

(define (collect-file-paths root-path include?)
  (let ([paths '()]
      [separator (string (directory-separator))])
    (let collect ([directory root-path])
      (for-each
        (lambda (name)
          (unless (or (equal? name ".") (equal? name ".."))
            (let ([path (string-append directory separator name)])
              (if (file-directory? path)
                (collect path)
                (when (include? path)
                  (set! paths (cons path paths)))))))
        (directory-list directory)))
    paths))
)
