#!/usr/bin/env scheme-script
;; -*- mode: scheme; coding: utf-8 -*- !#
;; Performance benchmark for type inference subsystem.
;; Run: source .akku/bin/activate && bash bin/benchmark-type-inference.sh [basic|advance] [max-results]
;; Direct Scheme use also accepts --list-cases and --case exact-name.
#!r6rs

(import
  (chezscheme)
  (scheme-langserver virtual-file-system file-node)
  (scheme-langserver virtual-file-system index-node)
  (scheme-langserver virtual-file-system document)
  (scheme-langserver analysis workspace)
  (scheme-langserver analysis type substitutions generator)
  (scheme-langserver analysis type domain-specific-language interpreter)
  (scheme-langserver protocol apis hover)
  (scheme-langserver util path)
  (scheme-langserver util association)
  (scheme-langserver util test))

;; ---------------------------------------------------------------------------
;; Benchmark harness
;; ---------------------------------------------------------------------------

(define-record-type benchmark-result
  (fields name real-ms cpu-ms gc-ms result-count steps cartesian-products allocated-bytes degradations peak-rss-kib))

(define (current-real-ms)
  (let ([t (current-time)])
    (+ (* 1000 (time-second t))
       (div (time-nanosecond t) 1000000))))

;; cpu-time returns a fixnum (ms) in script mode, not a time record.
;; sstats fields may also return numbers depending on the context.
(define (maybe-time->ms x)
  (if (record? x)
      (+ (* 1000 (time-second x)) (div (time-nanosecond x) 1000000))
      x))

(define benchmark-resource-contexts '())

(define (make-benchmark-environment)
  (let ([environment (make-type:environment '())])
    (set! benchmark-resource-contexts
      (cons (type:environment-resource-context environment) benchmark-resource-contexts))
    environment))

(define (peak-rss-kib)
  (if (not (file-exists? "/proc/self/status"))
    #f
    (call-with-port
      (open-file-input-port "/proc/self/status" (file-options) 'block (make-transcoder (utf-8-codec)))
      (lambda (port)
        (let loop ()
          (let ([line (get-line port)])
            (cond
              [(eof-object? line) #f]
              [(and (>= (string-length line) 6)
                  (string=? "VmHWM:" (substring line 0 6)))
                (read (open-string-input-port (substring line 6 (string-length line))))]
              [else (loop)])))))))

(define (resource-total contexts accessor)
  (fold-left (lambda (total context) (+ total (accessor context))) 0 contexts))

(define (resource-degradations contexts)
  (fold-left
    (lambda (all context)
      (fold-left
        (lambda (reasons reason)
          (if (memq reason reasons) reasons (append reasons (list reason))))
        all
        (type:resource-context-degradations context)))
    '()
    contexts))

(define (run-once name thunk)
  (collect)
  (set! benchmark-resource-contexts '())
  (let ([real0 (current-real-ms)]
      [cpu0 (cpu-time)]
      [gc0 (maybe-time->ms (sstats-gc-cpu (statistics)))])
    (let ([result (thunk)])
      (let* ([real1 (current-real-ms)]
          [cpu1 (cpu-time)]
          [gc1 (maybe-time->ms (sstats-gc-cpu (statistics)))]
          [contexts benchmark-resource-contexts])
        (make-benchmark-result
          name
          (- real1 real0)
          (- cpu1 cpu0)
          (- gc1 gc0)
          (if (list? result) (length result) 0)
          (resource-total contexts type:resource-context-steps)
          (resource-total contexts type:resource-context-cartesian-products)
          (resource-total contexts type:resource-context-allocated-bytes)
          (resource-degradations contexts)
          (peak-rss-kib))))))

(define (run-benchmark name runs thunk)
  (let ([samples (let loop ([i 0] [acc '()])
                   (if (= i runs)
                       (reverse acc)
                       (loop (+ i 1) (cons (run-once name thunk) acc))))])
    (let* ([average
             (lambda (accessor)
               (round (/ (apply + (map accessor samples)) runs)))]
        [rss-values (filter number? (map benchmark-result-peak-rss-kib samples))]
        [degradations
          (fold-left
            (lambda (all sample)
              (fold-left
                (lambda (reasons reason)
                  (if (memq reason reasons) reasons (append reasons (list reason))))
                all
                (benchmark-result-degradations sample)))
            '()
            samples)])
      (make-benchmark-result
        name
        (average benchmark-result-real-ms)
        (average benchmark-result-cpu-ms)
        (average benchmark-result-gc-ms)
        (benchmark-result-result-count (car samples))
        (average benchmark-result-steps)
        (average benchmark-result-cartesian-products)
        (average benchmark-result-allocated-bytes)
        degradations
        (and (pair? rss-values) (apply max rss-values))))))

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(define benchmark-workspaces (make-hashtable equal-hash equal?))

(define (setup-workspace path-root type-inference?)
  (let ([key (cons path-root type-inference?)])
    (or (hashtable-ref benchmark-workspaces key #f)
      (let ([workspace (init-workspace path-root 'akku 'r6rs #f type-inference?)])
        (hashtable-set! benchmark-workspaces key workspace)
        workspace))))

(define (fresh-workspace path-root type-inference?)
  (init-workspace path-root 'akku 'r6rs #f type-inference?))

(define (find-def document name)
  (let ([root (car (document-index-node-list document))])
    (find-define-by-name root name)))

;; ---------------------------------------------------------------------------
;; Benchmark definitions
;; ---------------------------------------------------------------------------

(define benchmarks '())

(define (register-benchmark name runs thunk)
  (set! benchmarks (append benchmarks (list (cons name (cons runs thunk))))))

;; 1. init-workspace without type inference
(register-benchmark
  "init-workspace (no ti)" 3
  (lambda ()
    (fresh-workspace (current-directory) #f)
    '()))

;; 2. init-workspace with type inference
(register-benchmark
  "init-workspace (with ti)" 1
  (lambda ()
    (fresh-workspace (current-directory) #t)
    '()))

;; 3. construct-substitutions for binary-search document
(let ([workspace #f] [document #f])
  (register-benchmark
    "construct-substitutions binary-search" 3
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #f))
        (let ([node (walk-file (workspace-file-node workspace)
                               (string-append (current-directory) "/util/binary-search.sls"))])
          (set! document (file-node-document node))))
      (construct-substitutions-for document)
      '())))

;; 4a. type:interpret-result-list for natural-order-compare (define node)
(let ([workspace #f] [document #f] [target-node #f])
  (register-benchmark
    "type:interpret natural-order-compare def" 3
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #f))
        (let ([node (walk-file (workspace-file-node workspace)
                               (string-append (current-directory) "/util/natural-order-compare.sls"))])
          (set! document (file-node-document node))
          (construct-substitutions-for document)
          (set! target-node
            (find-define-by-name (car (document-index-node-list document)) 'natural-order-compare))))
      (type:interpret-result-list target-node (make-benchmark-environment)))))

;; 4b. type:interpret-result-list for natural-order-compare (case-lambda node)
(let ([workspace #f] [document #f] [target-node #f])
  (register-benchmark
    "type:interpret natural-order-compare cl" 3
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #f))
        (let ([node (walk-file (workspace-file-node workspace)
                               (string-append (current-directory) "/util/natural-order-compare.sls"))])
          (set! document (file-node-document node))
          (construct-substitutions-for document)
          (let ([def-node (find-define-by-name (car (document-index-node-list document)) 'natural-order-compare)])
            (set! target-node (cadr (index-node-children def-node))))))
      (type:interpret-result-list target-node (make-benchmark-environment)))))

;; 5a. type:interpret-result-list for assq-ref (define node)
(let ([workspace #f] [document #f] [target-node #f])
  (register-benchmark
    "type:interpret assq-ref def" 3
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #f))
        (let ([node (walk-file (workspace-file-node workspace)
                               (string-append (current-directory) "/util/association.sls"))])
          (set! document (file-node-document node))
          (construct-substitutions-for document)
          (set! target-node
            (find-define-by-name (car (document-index-node-list document)) 'assq-ref))))
      (type:interpret-result-list target-node (make-benchmark-environment)))))

;; 5b. type:interpret-result-list for assq-ref (case-lambda node)
(let ([workspace #f] [document #f] [target-node #f])
  (register-benchmark
    "type:interpret assq-ref cl" 3
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #f))
        (let ([node (walk-file (workspace-file-node workspace)
                               (string-append (current-directory) "/util/association.sls"))])
          (set! document (file-node-document node))
          (construct-substitutions-for document)
          (let ([def-node (find-define-by-name (car (document-index-node-list document)) 'assq-ref)])
            (set! target-node (cadr (index-node-children def-node))))))
      (type:interpret-result-list target-node (make-benchmark-environment)))))

;; 6a. type:interpret-result-list for binary-search (define node)
(let ([workspace #f] [document #f] [target-node #f])
  (register-benchmark
    "type:interpret binary-search def" 1
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #f))
        (let ([node (walk-file (workspace-file-node workspace)
                               (string-append (current-directory) "/util/binary-search.sls"))])
          (set! document (file-node-document node))
          (construct-substitutions-for document)
          (set! target-node
            (find-define-by-name (car (document-index-node-list document)) 'binary-search))))
      (type:interpret-result-list target-node (make-benchmark-environment)))))

;; 6b. type:interpret-result-list for binary-search (case-lambda node)
(let ([workspace #f] [document #f] [target-node #f])
  (register-benchmark
    "type:interpret binary-search cl" 1
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #f))
        (let ([node (walk-file (workspace-file-node workspace)
                               (string-append (current-directory) "/util/binary-search.sls"))])
          (set! document (file-node-document node))
          (construct-substitutions-for document)
          (let ([def-node (find-define-by-name (car (document-index-node-list document)) 'binary-search)])
            (set! target-node (cadr (index-node-children def-node))))))
      (type:interpret-result-list target-node (make-benchmark-environment)))))

;; 7. hover API without type inference (binary-search)
(let ([workspace #f])
  (register-benchmark
    "hover binary-search (no ti)" 3
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #f)))
      (let* ([target-path (string-append (current-directory) "/util/binary-search.sls")]
             [uri (path->uri target-path)]
             [file-node (walk-file (workspace-file-node workspace) target-path)]
             [document (file-node-document file-node)]
             [root-node (car (document-index-node-list document))]
             [def-node (find-define-by-name root-node 'binary-search)]
             [name-node (define-node->name-node def-node)]
             [cursor-pos (document+bias->position-list document (index-node-start name-node))])
        (hover workspace (make-alist
                           'textDocument (make-alist 'uri uri)
                           'position (make-alist 'line (car cursor-pos) 'character (cadr cursor-pos))))
        '()))))

;; 8. hover API with type inference (assq-ref)
(let ([workspace #f])
  (register-benchmark
    "hover assq-ref (with ti)" 1
    (lambda ()
      (unless workspace
        (set! workspace (setup-workspace (current-directory) #t)))
      (let* ([target-path (string-append (current-directory) "/util/association.sls")]
             [uri (path->uri target-path)]
             [file-node (walk-file (workspace-file-node workspace) target-path)]
             [document (file-node-document file-node)]
             [root-node (car (document-index-node-list document))]
             [def-node (find-define-by-name root-node 'assq-ref)]
             [name-node (define-node->name-node def-node)]
             [cursor-pos (document+bias->position-list document (index-node-start name-node))])
        (hover workspace (make-alist
                           'textDocument (make-alist 'uri uri)
                           'position (make-alist 'line (car cursor-pos) 'character (cadr cursor-pos))))
        '()))))

;; ---------------------------------------------------------------------------
;; Run & report
;; ---------------------------------------------------------------------------

(define (pad str width)
  (let ([len (string-length str)])
    (if (>= len width)
        str
        (string-append str (make-string (- width len) #\space)))))

(define (format-degradations degradations)
  (let loop ([rest degradations] [result ""])
    (if (null? rest)
      result
      (loop
        (cdr rest)
        (if (string=? result "")
          (symbol->string (car rest))
          (string-append result "," (symbol->string (car rest))))))))

(define (print-header mode max-results max-allocated-bytes)
  (display "\n")
  (display "Type Inference Benchmark Report\n")
  (display "mode: ")
  (display mode)
  (display ", max-results: ")
  (display max-results)
  (display ", max-allocated-bytes: ")
  (display max-allocated-bytes)
  (display "\n\n")
  (display (pad "Benchmark" 38))
  (display (pad "Real(ms)" 10))
  (display (pad "CPU(ms)" 10))
  (display (pad "GC(ms)" 10))
  (display (pad "Results" 9))
  (display (pad "Steps" 10))
  (display (pad "Products" 10))
  (display (pad "Allocated" 14))
  (display (pad "RSS(KiB)" 12))
  (display "Degradations\n")
  (display (make-string 123 #\-))
  (display "\n"))

(define (print-result r)
  (display (pad (benchmark-result-name r) 38))
  (display (pad (number->string (benchmark-result-real-ms r)) 10))
  (display (pad (number->string (benchmark-result-cpu-ms r)) 10))
  (display (pad (number->string (benchmark-result-gc-ms r)) 10))
  (display (pad (number->string (benchmark-result-result-count r)) 9))
  (display (pad (number->string (benchmark-result-steps r)) 10))
  (display (pad (number->string (benchmark-result-cartesian-products r)) 10))
  (display (pad (number->string (benchmark-result-allocated-bytes r)) 14))
  (display (pad
    (if (benchmark-result-peak-rss-kib r)
      (number->string (benchmark-result-peak-rss-kib r))
      "n/a")
    12))
  (display (format-degradations (benchmark-result-degradations r)))
  (display "\n"))

(define (write-json results path mode max-results max-allocated-bytes)
  (call-with-port
    (open-file-output-port path (file-options replace) 'block (make-transcoder (utf-8-codec)))
    (lambda (p)
      (display "{\n  \"timestamp\": \"" p)
      (display (date-and-time) p)
      (display "\",\n  \"mode\": \"" p)
      (display mode p)
      (display "\",\n  \"max_results\": " p)
      (display max-results p)
      (display ",\n  \"max_allocated_bytes\": " p)
      (display (or max-allocated-bytes 'null) p)
      (display ",\n  \"results\": [\n" p)
      (let loop ([rs results])
        (unless (null? rs)
          (let ([r (car rs)])
            (display "    {\n" p)
            (display "      \"name\": \"" p)
            (display (benchmark-result-name r) p)
            (display "\",\n      \"real_ms\": " p)
            (display (benchmark-result-real-ms r) p)
            (display ",\n      \"cpu_ms\": " p)
            (display (benchmark-result-cpu-ms r) p)
            (display ",\n      \"gc_ms\": " p)
            (display (benchmark-result-gc-ms r) p)
            (display ",\n      \"result_count\": " p)
            (display (benchmark-result-result-count r) p)
            (display ",\n      \"steps\": " p)
            (display (benchmark-result-steps r) p)
            (display ",\n      \"cartesian_products\": " p)
            (display (benchmark-result-cartesian-products r) p)
            (display ",\n      \"allocated_bytes\": " p)
            (display (benchmark-result-allocated-bytes r) p)
            (display ",\n      \"degradations\": \"" p)
            (display (format-degradations (benchmark-result-degradations r)) p)
            (display "\",\n      \"peak_rss_kib\": " p)
            (display (or (benchmark-result-peak-rss-kib r) 'null) p)
            (display "\n    }" p))
          (if (null? (cdr rs))
            (display "\n" p)
            (display ",\n" p))
          (loop (cdr rs))))
      (display "  ]\n}\n" p))))

(define (parse-max-results text)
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

(define (run-registered-benchmarks selected-case)
  (let ([selected
          (if selected-case
            (filter (lambda (benchmark) (string=? selected-case (car benchmark))) benchmarks)
            benchmarks)])
    (when (null? selected)
      (display "Unknown benchmark case\n")
      (exit 2))
    (let loop ([remaining selected] [results '()])
      (if (null? remaining)
        (reverse results)
        (let* ([b (car remaining)]
            [name (car b)]
            [runs (cadr b)]
            [thunk (cddr b)])
          (display "Running ")
          (display name)
          (display " ...")
          (flush-output-port (current-output-port))
          (let ([r (run-benchmark name runs thunk)])
            (display " done\n")
            (print-result r)
            (loop (cdr remaining) (cons r results))))))))

(define (main mode max-results max-allocated-bytes selected-case)
  (print-header mode max-results max-allocated-bytes)
  (let ([results (run-registered-benchmarks selected-case)])
    (display (make-string 123 #\-))
    (display "\n")
    (let ([json-path
            (or (getenv "BENCHMARK_JSON_PATH")
              (if (eq? mode 'advance)
                "benchmark-type-inference-advance.json"
                "benchmark-type-inference.json"))])
      (write-json results json-path mode max-results max-allocated-bytes)
      (display "\nWrote JSON results to ")
      (display json-path)
      (display "\n"))))

(define (print-usage)
  (display "Usage: scheme --script bin/benchmark-type-inference.ss [basic|advance] [max-results] [--case exact-name]\n")
  (display "       scheme --script bin/benchmark-type-inference.ss --list-cases\n")
  (display "       TYPE_INFERENCE_MAX_ALLOCATED_BYTES optionally enables the soft byte budget\n"))

(let ([args (command-line-arguments)])
  (cond
    [(and (pair? args) (string=? "--list-cases" (car args)))
      (when (not (null? (cdr args)))
        (print-usage)
        (exit 1))
      (for-each
        (lambda (benchmark)
          (display (car benchmark))
          (newline))
        benchmarks)]
    [else
      (let* ([mode (if (null? args) 'basic (string->symbol (car args)))]
          [max-results
            (if (>= (length args) 2)
              (parse-max-results (cadr args))
              (type:default-max-results))]
          [max-allocated-bytes
            (parse-max-allocated-bytes (getenv "TYPE_INFERENCE_MAX_ALLOCATED_BYTES"))]
          [rest (if (>= (length args) 2) (cddr args) '())]
          [selected-case
            (cond
              [(null? rest) #f]
              [(and (= (length rest) 2) (string=? "--case" (car rest)))
                (cadr rest)]
              [else
                (print-usage)
                (exit 1)])])
        (when (not (memq mode '(basic advance)))
          (print-usage)
          (exit 1))
        (parameterize ([type-inference-advanced? (eq? mode 'advance)]
            [type:default-max-results max-results]
            [type:default-max-allocated-bytes max-allocated-bytes])
          (main mode max-results max-allocated-bytes selected-case)))]))
