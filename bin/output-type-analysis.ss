(import 
  (chezscheme)
  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system document)
  (scheme-langserver virtual-file-system library-node)
  (scheme-langserver virtual-file-system index-node)

  (scheme-langserver util dedupe)
  (scheme-langserver analysis type domain-specific-language interpreter)
  (scheme-langserver analysis type semantic-subtyping display)
  (scheme-langserver analysis workspace)
  (scheme-langserver analysis identifier reference)
  (scheme-langserver analysis identifier rules library-import)
  (scheme-langserver analysis type substitutions generator))

(define inference-mode (or (getenv "TYPE_INFERENCE_MODE") "advance"))
(unless (member inference-mode '("basic" "advance"))
  (display "TYPE_INFERENCE_MODE must be basic or advance\n")
  (exit 1))
(type-inference-advanced? (string=? inference-mode "advance"))

(define quality-identifiers 0)
(define quality-precise 0)
(define quality-partial 0)
(define quality-imprecise 0)
(define quality-no-info 0)
(define quality-candidates 0)
(define quality-degradations '())

(define (note-degradations! context)
  (for-each
    (lambda (reason)
      (let ([entry (assq reason quality-degradations)])
        (if entry
          (set-cdr! entry (+ (cdr entry) 1))
          (set! quality-degradations
            (append quality-degradations (list (cons reason 1)))))))
    (type:resource-context-degradations context)))

(define (precise-value? expression)
  (let walk ([value expression] [visited '()])
    (cond
      [(or (eq? 'something? value) (index-node? value)) #f]
      [(identifier-reference? value) #t]
      [(symbol? value) #t]
      [(null? value) #t]
      [(pair? value)
        (and (not (memq value visited))
          (let ([next-visited (cons value visited)])
            (cond
              [(memq (car value) '(inner:list? inner:vector? inner:pair?))
                (for-all (lambda (item) (walk item next-visited)) (cdr value))]
              [(and (list? value) (= (length value) 3) (eq? '<- (cadr value)))
                (and (walk (car value) next-visited)
                  (walk (caddr value) next-visited))]
              [else #f])))]
      [else #t])))

(define (precise-candidate? expression)
  (if (and (list? expression) (= (length expression) 3) (eq? '<- (cadr expression)))
    (precise-value? (car expression))
    (precise-value? expression)))

(define (note-quality! types)
  (set! quality-identifiers (+ quality-identifiers 1))
  (set! quality-candidates (+ quality-candidates (length types)))
  (let ([precise-count (length (filter precise-candidate? types))])
    (cond
      [(null? types) (set! quality-no-info (+ quality-no-info 1))]
      [(= precise-count (length types))
        (set! quality-precise (+ quality-precise 1))]
      [(zero? precise-count)
        (set! quality-imprecise (+ quality-imprecise 1))]
      [else (set! quality-partial (+ quality-partial 1))])))

(define (write-quality-summary!)
  (let ([path (getenv "TYPE_QUALITY_SUMMARY_PATH")])
    (when path
      (call-with-port
        (open-file-output-port path (file-options replace) 'block (make-transcoder (utf-8-codec)))
        (lambda (port)
          (write
            `((mode . ,(string->symbol inference-mode))
              (max-results . ,(type:default-max-results))
              (max-allocated-bytes . ,(type:default-max-allocated-bytes))
              (identifiers . ,quality-identifiers)
              (precise . ,quality-precise)
              (partial . ,quality-partial)
              (imprecise . ,quality-imprecise)
              (no-info . ,quality-no-info)
              (candidates . ,quality-candidates)
              (degradations . ,quality-degradations)
              (correctness . unreviewed))
            port)
          (newline port))))))

(define (detect-file-filter path)
  (if (file-directory? (string-append path "/.akku"))
    'akku
    'txt))

(define (parse-library-name str)
  (read (open-string-input-port str)))

(define (recursive-top identifier-reference)
  (if (null? (identifier-reference-parents identifier-reference))
    `(,identifier-reference)
    (apply append (map recursive-top (identifier-reference-parents identifier-reference)))))

(define (dedupe-identifiers identifier-list)
  (let ([seen (make-eq-hashtable)])
    (filter
      (lambda (ref)
        (let ([id (identifier-reference-identifier ref)])
          (if (hashtable-ref seen id #f)
            #f
            (begin
              (hashtable-set! seen id #t)
              #t))))
      identifier-list)))

(define (write-identifier-types! identifier-reference port)
  (put-string port "identifier:\t")
  (put-string port (symbol->string (identifier-reference-identifier identifier-reference)))
  (put-string port "\n")
  ;;P2: semantic compaction (same pipeline as hover): anti-chain
  ;;absorption is a semantic equality, so the report never loses
  ;;information -- dominated overloads collapse (e.g. the 73-signature
  ;;numeric-tower cross product of natural-order-compare). The final
  ;;dedupe on rendered strings covers candidates whose only observable
  ;;identity IS the rendering (bare index-node candidates are distinct
  ;;records yet print identically); hover does the same.
  (let* ([types
          (apply append
            (map
              (lambda (ir)
                (if (or
                    (null? (identifier-reference-document ir))
                    (not (null? (identifier-reference-type-expressions ir))))
                  (identifier-reference-type-expressions ir)
                  (let* ([environment (make-type:environment '())]
                      [result
                        (type:interpret-result-list
                          (identifier-reference-index-node ir) environment)])
                    (note-degradations! (type:environment-resource-context environment))
                    result)))
              (recursive-top identifier-reference)))]
      [limit (greatest-fixnum)] ;no truncation in the full report: this
                                ;script's only job is dumping every candidate
      )
    (note-quality! types)
    (call-with-values
      (lambda () (sem:compact-display types limit))
      (lambda (items total truncated?)
        (let ([lines
                (dedupe
                  (append
                    (apply append
                      (map
                        (lambda (item)
                          (map
                            (lambda (str)
                              (if (and (eq? 'rep (car item)) (> (caddr item) 1))
                                (string-append str "  (x" (number->string (caddr item)) ")")
                                str))
                            (type:interpret->strings (cadr item))))
                        items))
                    (if truncated?
                      (list (string-append "... " (number->string total) " candidates total"))
                      '())))])
          (for-each
            (lambda (str)
              (put-string port "type:\t\t")
              (put-string port str)
              (put-string port "\n"))
            lines))))))

(define (step-library-identifiers current-library-node port)
  (let loop ([file-nodes (library-node-file-nodes current-library-node)])
    (if (null? file-nodes)
      (map (lambda (c) (step-library-identifiers c port)) (library-node-children current-library-node))
      (let* ([file-node (car file-nodes)]
          [target-document (file-node-document file-node)]
          [index-node-list (document-index-node-list target-document)]
          [identifier-list (apply append 
                              (map 
                                (lambda (index-node) 
                                  (import-from-external-index-node target-document index-node)) 
                                index-node-list))]
          [library-name (string-append "(" (library-node-name->string current-library-node) ")")]
          [path (file-node-path file-node)])
        (let ([deduped (dedupe-identifiers identifier-list)])
          (unless (null? deduped)
            (pretty-print library-name)
            (pretty-print path)
            (put-string port "library:\t")
            (put-string port library-name)
            (put-string port "\n")
            (put-string port "path:\t\t")
            (put-string port path)
            (put-string port "\n")
            (map (lambda (ref) (write-identifier-types! ref port)) deduped)))
        (loop (cdr file-nodes))))))

(define (step-single-library library-node port)
  (let ([library-name (string-append "(" (library-node-name->string library-node) ")")]
        [file-nodes (library-node-file-nodes library-node)])
    (for-each
      (lambda (file-node)
        (let* ([path (file-node-path file-node)]
               [doc (file-node-document file-node)]
               [index-node-list (document-index-node-list doc)]
               [identifier-list (apply append
                               (map (lambda (index-node)
                                      (import-from-external-index-node doc index-node))
                                    index-node-list))])
          (let ([deduped (dedupe-identifiers identifier-list)])
            (unless (null? deduped)
              (pretty-print library-name)
              (pretty-print path)
              (put-string port "library:\t")
              (put-string port library-name)
              (put-string port "\n")
              (put-string port "path:\t\t")
              (put-string port path)
              (put-string port "\n")
              (for-each (lambda (ref) (write-identifier-types! ref port)) deduped)))))
      file-nodes)))

(define (parse-report-max-results text)
  (let ([value (string->number text)])
    (unless (and value (integer? value) (> value 0))
      (display "max-results must be a positive integer\n")
      (exit 1))
    value))

(define (parse-max-allocated-bytes text)
  (if (or (not text) (string=? text ""))
    #f
    (let ([value (string->number text)])
      (unless (and value (integer? value) (>= value 0))
        (display "TYPE_INFERENCE_MAX_ALLOCATED_BYTES must be a non-negative integer\n")
        (exit 1))
      value)))

(let* ([args (command-line-arguments)]
    [argc (length args)]
    [max-results
      (if (= argc 4)
        (parse-report-max-results (cadddr args))
        (type:default-max-results))]
    [max-allocated-bytes
      (parse-max-allocated-bytes (getenv "TYPE_INFERENCE_MAX_ALLOCATED_BYTES"))])
  (parameterize ([type:default-max-results max-results]
      [type:default-max-allocated-bytes max-allocated-bytes])
    (cond
      [(= argc 2)
        (let ([target-path (car args)]
            [output-path (cadr args)])
          (let* ([file-filter (detect-file-filter target-path)]
              [workspace (init-workspace target-path file-filter 'r6rs #f #t)]
              [root-library-node (workspace-library-node workspace)])
            (when (file-exists? output-path) (delete-file output-path))
            (call-with-output-file output-path
              (lambda (port)
                (step-library-identifiers root-library-node port)))))]
      [(or (= argc 3) (= argc 4))
        (let ([target-path (car args)]
            [library-name-string (cadr args)]
            [output-path (caddr args)])
          (let* ([name-list (parse-library-name library-name-string)]
              [file-filter (detect-file-filter target-path)]
              [workspace (init-workspace target-path file-filter 'r6rs #f #t)]
              [root-library-node (workspace-library-node workspace)]
              [target-library-node (walk-library name-list root-library-node)])
            (if (null? target-library-node)
              (begin
                (display (string-append "Library not found: " library-name-string "\n"))
                (exit 1))
              (begin
                (when (file-exists? output-path) (delete-file output-path))
                (call-with-output-file output-path
                  (lambda (port)
                    (step-single-library target-library-node port)))))))]
      [else
        (display "Usage:\n")
        (display "  Single library: scheme --script output-type-analysis.ss <dir> <lib-name> <out> [max-results]\n")
        (display "  All libraries:  scheme --script output-type-analysis.ss <dir> <out>\n")
        (exit 1)])
    (write-quality-summary!)))
