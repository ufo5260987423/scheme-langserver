(library (scheme-langserver analysis workspace)
  (export
    init-workspace
    init-virtual-file-system
    init-library-node
    init-document
    init-references
    call-with-workspace-cancellation-barrier
    workspace-cancellation-deferred?

    refresh-workspace
    refresh-workspace-for

    workspace?
    workspace-file-node
    workspace-file-node-set!
    workspace-mutex
    workspace-library-node
    workspace-library-node-set!
    workspace-file-linkage
    workspace-facet
    workspace-file-filter
    workspace-type-inference?
    workspace-top-environment
    workspace-undiagnosed-paths
    workspace-undiagnosed-paths-set!
    workspace-path->mtime-cache
    workspace-path->mtime-cache-set!

    update-file-node-with-tail

    attach-new-file
    attach-opened-document
    detach-opened-document
    attach-new-file-and-refresh

    save-workspace-cache-for!)
  (import
    (ufo-threaded-function)

    (chezscheme)
    (only (srfi :13 strings) string-suffix? string-prefix?)

    (scheme-langserver util path)
    (ufo-try)
    (scheme-langserver util io)
    (scheme-langserver util dedupe)
    (scheme-langserver util sub-list)

    (scheme-langserver analysis identifier meta)
    (scheme-langserver analysis type substitutions generator)

    (scheme-langserver analysis abstract-interpreter)
    (scheme-langserver analysis util)
    (scheme-langserver analysis tokenizer)

    (scheme-langserver analysis dependency file-linkage)

    (scheme-langserver analysis identifier rules library-import)

    (scheme-langserver analysis document-checker unused-imports)
    (scheme-langserver analysis document-checker unused-local-variables)
    (scheme-langserver analysis document-checker type-mismatches)

    (scheme-langserver analysis package-manager file-filter)

    (scheme-langserver virtual-file-system index-node)
    (scheme-langserver virtual-file-system document)
    (scheme-langserver virtual-file-system file-node)
    (scheme-langserver virtual-file-system library-node)

    (scheme-langserver analysis workspace-cache))

(define-record-type workspace
  (fields
    (mutable file-node)
    (mutable library-node)
    (mutable file-linkage)

    (immutable mutex)

    (immutable facet)
    (immutable file-filter)
    ;only for identifer catching and type inference
    (immutable threaded?)
    (immutable type-inference?)
    (immutable top-environment)

    (mutable undiagnosed-paths)
    (mutable path->mtime-cache)
    ; Child analysis threads do not access this field.
    (mutable cancellation-depth))
  (protocol
    (lambda (new)
      (case-lambda
        [(file-node library-node file-linkage facet threaded? type-inference? top-environment)
          (new file-node library-node file-linkage (if threaded? (make-mutex) '()) facet 'akku threaded? type-inference? top-environment '() (make-hashtable string-hash equal?) 0)]
        [(file-node library-node file-linkage facet file-filter threaded? type-inference? top-environment)
          (new file-node library-node file-linkage (if threaded? (make-mutex) '()) facet file-filter threaded? type-inference? top-environment '() (make-hashtable string-hash equal?) 0)]
        [(file-node library-node file-linkage facet file-filter threaded? type-inference? top-environment undiagnosed-paths)
          (new file-node library-node file-linkage (if threaded? (make-mutex) '()) facet file-filter threaded? type-inference? top-environment undiagnosed-paths (make-hashtable string-hash equal?) 0)]
        [(file-node library-node file-linkage facet file-filter threaded? type-inference? top-environment undiagnosed-paths path->mtime-cache)
          (new file-node library-node file-linkage (if threaded? (make-mutex) '()) facet file-filter threaded? type-inference? top-environment undiagnosed-paths path->mtime-cache 0)]))))

(define (workspace-cancellation-deferred? workspace-instance)
  (> (workspace-cancellation-depth workspace-instance) 0))

(define (private:exit-workspace-cancellation-barrier! workspace-instance)
  (workspace-cancellation-depth-set!
    workspace-instance
    (- (workspace-cancellation-depth workspace-instance) 1)))

(define (call-with-workspace-cancellation-barrier workspace-instance thunk)
  ; Engine expiry unwinds dynamic-wind without returning from thunk. Clear
  ; the depth only on an actual return or exception, not on engine suspension.
  (workspace-cancellation-depth-set!
    workspace-instance
    (+ (workspace-cancellation-depth workspace-instance) 1))
  (guard (c [else
              (private:exit-workspace-cancellation-barrier! workspace-instance)
              (raise c)])
    (call-with-values thunk
      (lambda results
        (private:exit-workspace-cancellation-barrier! workspace-instance)
        (apply values results)))))

(define (refresh-workspace workspace-instance)
  (let* ([path (file-node-path (workspace-file-node workspace-instance))]
      [root-file-node (init-virtual-file-system path '() (workspace-facet workspace-instance) (workspace-top-environment workspace-instance))]
      [root-library-node (init-library-node root-file-node (workspace-top-environment workspace-instance))]
      [file-linkage (init-file-linkage root-file-node root-library-node (workspace-top-environment workspace-instance))]
      [batches (get-init-reference-batches file-linkage)])
    (init-references workspace-instance batches)
    (workspace-file-node-set! workspace-instance root-file-node)
    (workspace-library-node-set! workspace-instance root-library-node)
    (workspace-file-linkage-set! workspace-instance file-linkage)
    (workspace-undiagnosed-paths-set! workspace-instance (apply append batches))
    workspace-instance))

(define (private:generate-facet file-filter path)
  (file-filter->predicate file-filter path))

(define (private:init-workspace-from-scratch path top-environment threaded? type-inference? facet file-filter)
  (let* ([root-file-node (init-virtual-file-system path '() facet top-environment)]
      [root-library-node (init-library-node root-file-node top-environment)]
      [file-linkage (init-file-linkage root-file-node root-library-node top-environment)]
      [batches (get-init-reference-batches file-linkage)]
      [workspace-instance (make-workspace root-file-node root-library-node file-linkage facet file-filter threaded? type-inference? top-environment (apply append batches))])
    (init-references workspace-instance batches)
    workspace-instance))

(define (private:clear-file-node-diagnoses file-node)
  (when (not (file-node-folder? file-node))
    (document-diagnoses-set! (file-node-document file-node) '()))
  (for-each private:clear-file-node-diagnoses (file-node-children file-node)))

(define (private:path->id-map->alist path->id-map)
  (let-values ([(keys values) (hashtable-entries path->id-map)])
    (let loop ([i 0] [result '()])
      (if (>= i (vector-length keys))
        result
        (loop (+ i 1) (cons (cons (vector-ref keys i) (vector-ref values i)) result))))))

(define (private:alist->path->id-map alist)
  (let ([ht (make-hashtable string-hash equal?)])
    (for-each
      (lambda (pair)
        (hashtable-set! ht (car pair) (cdr pair)))
      alist)
    ht))

(define (private:collect-file-mtimes root-file-node)
  (let ([result '()])
    (let loop ([node root-file-node])
      (if (file-node-folder? node)
        (for-each loop (file-node-children node))
        (guard (e [else #f])
          (let* ([path (file-node-path node)]
                 [mtime (file-modification-time path)])
            (set! result (cons (cons path (cons (time-second mtime) (time-nanosecond mtime))) result))))))
    result))

(define (private:mtime-matches? cached-mtime disk-mtime)
  (and cached-mtime
       (let ([cached-second (if (pair? cached-mtime) (car cached-mtime) (time-second cached-mtime))]
             [cached-nsec (if (pair? cached-mtime) (cdr cached-mtime) (time-nanosecond cached-mtime))])
         (and (= cached-second (time-second disk-mtime))
              (= cached-nsec (time-nanosecond disk-mtime))))))

(define (private:prepare-workspace-payload workspace)
  ;;1. Diagnoses are now persisted so that clients can receive them immediately after loading the cache without re-running the full analysis.
  ;;2. (removed 2026-10-21) procedure-valued fields no longer exist -- the
  ;;generator/expander machinery was retired with route 2.
  ;; 3. Clear workspace undiagnosed-paths; it will be repopulated after load.
  (workspace-undiagnosed-paths-set! workspace '())
  ;;4. Convert file-linkage path->id-map (equal-hashtable, not FASL-serializable) to an alist and store it separately in the payload.
  (let* ([linkage (workspace-file-linkage workspace)]
      [path->id-alist (private:path->id-map->alist (file-linkage-path->id-map linkage))]
      [path->mtime-alist (private:collect-file-mtimes (workspace-file-node workspace))])
    (file-linkage-path->id-map-set! linkage (make-eq-hashtable))
    ;; Return serializable alist payload
    `((file-node . ,(workspace-file-node workspace))
      (library-node . ,(workspace-library-node workspace))
      (file-linkage . ,linkage)
      (path->id-alist . ,path->id-alist)
      (path->mtime-alist . ,path->mtime-alist)
      (threaded? . ,(workspace-threaded? workspace))
      (type-inference? . ,(workspace-type-inference? workspace))
      (top-environment . ,(workspace-top-environment workspace))
      (file-filter . ,(workspace-file-filter workspace))
      (undiagnosed-paths . ,(workspace-undiagnosed-paths workspace)))))

(define (rebuild-workspace-from-payload payload file-filter path threaded?)
  (let ([file-node (cdr (assq 'file-node payload))]
      [library-node (cdr (assq 'library-node payload))]
      [file-linkage (cdr (assq 'file-linkage payload))]
      [path->id-alist (cdr (assq 'path->id-alist payload))]
      [path->mtime-alist (cdr (assq 'path->mtime-alist payload))]
      [type-inference? (cdr (assq 'type-inference? payload))]
      [top-environment (cdr (assq 'top-environment payload))]
      [undiagnosed-paths (cdr (assq 'undiagnosed-paths payload))])
    (file-linkage-path->id-map-set! file-linkage (private:alist->path->id-map path->id-alist))
    (let* ([facet (file-filter->predicate file-filter path)]
        [path->mtime-cache (make-hashtable string-hash equal?)]
        [workspace-instance (make-workspace file-node library-node file-linkage facet file-filter threaded? type-inference? top-environment undiagnosed-paths path->mtime-cache)])
      (for-each
        (lambda (pair)
          (when (pair? pair)
            (hashtable-set! path->mtime-cache (car pair) (cdr pair))))
        (if (list? path->mtime-alist) path->mtime-alist '()))
      workspace-instance)))


(define (private:file-content-changed? path cached-text cached-mtime)
  ;;Fast path: if we have a cached mtime and it matches the disk, the file has not changed.  Avoid the expensive read-string + string=? fallback.
  (if (guard (e [else #f])
        (private:mtime-matches? cached-mtime (file-modification-time path)))
    #f
    (or (not (file-exists? path))
        (guard (e [else #t])
          (let ([disk-text (read-string path)])
            (not (string=? cached-text disk-text)))))))

(define (private:collect-cached-file-paths workspace-instance)
  (let ([paths '()])
    (let loop ([node (workspace-file-node workspace-instance)])
      (if (file-node-folder? node)
        (for-each loop (file-node-children node))
        (set! paths (cons (file-node-path node) paths))))
    paths))

(define (private:collect-disk-file-paths root-path facet)
  (let ([paths '()]
        [sep (string (directory-separator))])
    (let collect ([dir root-path])
      (for-each
        (lambda (name)
          (unless (or (equal? name ".") (equal? name ".."))
            (let ([path (string-append dir sep name)])
              (if (file-directory? path)
                (collect path)
                (when (facet path)
                  (set! paths (cons path paths)))))))
        (directory-list dir)))
    paths))

(define (private:delete-library-node-if-empty! library-node)
  (when (and (null? (library-node-file-nodes library-node))
             (null? (library-node-children library-node))
             (not (null? (library-node-parent library-node))))
    (delete-library-node-from-tree library-node)))

(define (private:delete-file-node workspace-instance target-path)
  (let* ([root-file-node (workspace-file-node workspace-instance)]
         [root-library-node (workspace-library-node workspace-instance)]
         [linkage (workspace-file-linkage workspace-instance)]
         [file-node (walk-file root-file-node target-path)])
    (when (file-node? file-node)
      ;; 1. Remove from file-linkage
      (shrink-file-linkage! linkage target-path)
      ;; 2. Remove from library-node tree
      (let ([library-identifiers-list
              (get-library-identifiers-list (file-node-document file-node) (workspace-top-environment workspace-instance))])
        (for-each
          (lambda (library-identifiers)
            (let ([library-node (walk-library library-identifiers root-library-node)])
              (when (library-node? library-node)
                (library-node-file-nodes-set!
                  library-node
                  (filter
                    (lambda (fn) (not (equal? target-path (file-node-path fn))))
                    (library-node-file-nodes library-node)))
                (private:delete-library-node-if-empty! library-node))))
          library-identifiers-list))
      ;; 3. Remove from parent file-node children
      (let ([parent (file-node-parent file-node)])
        (file-node-children-set!
          parent
          (filter
            (lambda (child) (not (eq? child file-node)))
            (file-node-children parent)))))))

(define (private:build-path->file-node-ht root-file-node)
  (let ([ht (make-hashtable string-hash equal?)])
    (let walk ([node root-file-node])
      (if (file-node-folder? node)
        (for-each walk (file-node-children node))
        (hashtable-set! ht (file-node-path node) node)))
    ht))

(define (private:cache-consistency-check workspace-instance)
  ;; Returns three values: (changed-paths deleted-paths new-paths)
  (let* ([facet (workspace-facet workspace-instance)]
         [root-path (file-node-path (workspace-file-node workspace-instance))]
         [cached-paths (private:collect-cached-file-paths workspace-instance)]
         [disk-paths (private:collect-disk-file-paths root-path facet)]
         [cached-ht (make-hashtable string-hash equal?)]
         [disk-ht (make-hashtable string-hash equal?)]
         [path->mtime-cache (workspace-path->mtime-cache workspace-instance)]
         [path->file-node-ht (private:build-path->file-node-ht (workspace-file-node workspace-instance))]
         [changed '()]
         [deleted '()]
         [new '()])
    (for-each (lambda (p) (hashtable-set! cached-ht p #t)) cached-paths)
    (for-each (lambda (p) (hashtable-set! disk-ht p #t)) disk-paths)
    ;; Check cached paths: changed or deleted
    (for-each
      (lambda (cached-path)
        (if (hashtable-ref disk-ht cached-path #f)
          (let ([file-node (hashtable-ref path->file-node-ht cached-path #f)]
                [cached-mtime (hashtable-ref path->mtime-cache cached-path #f)])
            (when (and (file-node? file-node)
                       (private:file-content-changed?
                         cached-path
                         (document-text (file-node-document file-node))
                         cached-mtime))
              (set! changed (cons cached-path changed))))
          (set! deleted (cons cached-path deleted))))
      cached-paths)
    ;; Check disk paths: new files
    (for-each
      (lambda (disk-path)
        (unless (hashtable-ref cached-ht disk-path #f)
          (set! new (cons disk-path new))))
      disk-paths)
    (values changed deleted new)))

(define (private:apply-cache-incremental-refresh! workspace-instance changed-paths new-paths)
  (let* ([root-file-node (workspace-file-node workspace-instance)]
         [facet (workspace-facet workspace-instance)]
         [top-environment (workspace-top-environment workspace-instance)])
    ;; 1. Attach new files
    (let ([new-file-nodes
            (filter
              file-node?
              (map
                (lambda (path) (attach-new-file path root-file-node facet top-environment))
                new-paths))])
      ;; 2. Update changed files
      (for-each
        (lambda (path)
          (let ([file-node (walk-file root-file-node path)]
                [text (read-string path)])
            (when (and (file-node? file-node) (string? text))
              (update-file-node-with-tail workspace-instance file-node text))))
        changed-paths)
      ;; 3. Refresh changed and new files
      (for-each
        (lambda (file-node) (refresh-workspace-for workspace-instance file-node))
        (append
          new-file-nodes
          (filter
            file-node?
            (map (lambda (path) (walk-file root-file-node path)) changed-paths)))))))

(define (private:try-load-workspace-cache cache-path path file-filter top-environment threaded? type-inference?)
  (and cache-path
       (file-filter-config-serializable? file-filter)
       (workspace-cache-available? cache-path)
       (guard (ex (else #f))
         (let ([payload (load-workspace-cache cache-path file-filter top-environment type-inference? threaded?)])
           (let ([workspace-instance
                   (rebuild-workspace-from-payload
                     payload
                     file-filter
                     path
                     threaded?)])
             (let-values ([(changed deleted new) (private:cache-consistency-check workspace-instance)])
               (cond
                 [(and (null? changed) (null? deleted) (null? new))
                  (workspace-undiagnosed-paths-set! workspace-instance
                    (sort string<? (private:collect-cached-file-paths workspace-instance)))
                  workspace-instance]
                 [else
                   ;; Phase 3: true incremental refresh
                   (for-each
                     (lambda (target-path) (private:delete-file-node workspace-instance target-path))
                     deleted)
                   (private:apply-cache-incremental-refresh! workspace-instance changed new)
                   (workspace-undiagnosed-paths-set! workspace-instance
                     (sort string<? (private:collect-cached-file-paths workspace-instance)))
                   workspace-instance])))))))

(define (save-workspace-cache-for! workspace cache-path top-environment type-inference? threaded?)
  (when (file-filter-config-serializable? (workspace-file-filter workspace))
    (save-workspace-cache! (private:prepare-workspace-payload workspace) cache-path (workspace-file-filter workspace) top-environment type-inference? threaded?)))

(define init-workspace
  (case-lambda
    [(path) (init-workspace path 'akku 'r6rs #f #f #f)]
    [(path threaded?) (init-workspace path 'akku 'r6rs threaded? #f #f)]
    [(path threaded? type-inference?) (init-workspace path 'akku 'r6rs threaded? type-inference? #f)]
    [(path identifier threaded? type-inference?) (init-workspace path identifier 'r6rs threaded? type-inference? #f)]
    [(path identifier top-environment threaded? type-inference?)
      (init-workspace path identifier top-environment threaded? type-inference? #f)]
    ;;The 6th argument is overloaded for backward compatibility: - procedure => a custom facet filter (old behavior)
    ;;- string or #f => cache-path (new behavior), facet is generated from identifier
    [(path identifier top-environment threaded? type-inference? sixth)
      (if (procedure? sixth)
        (init-workspace path identifier top-environment threaded? type-inference? sixth identifier #f)
        (init-workspace path identifier top-environment threaded? type-inference? (private:generate-facet identifier path) identifier sixth))]
    [(path identifier top-environment threaded? type-inference? facet cache-path)
      (init-workspace path identifier top-environment threaded? type-inference? facet identifier cache-path)]
    [(path _identifier top-environment threaded? type-inference? facet file-filter cache-path)
      (init-workspace-cache-registry!)
      (or (private:try-load-workspace-cache cache-path path file-filter top-environment threaded? type-inference?)
          (private:init-workspace-from-scratch path top-environment threaded? type-inference? facet file-filter))]))

;;head -[linkage]->files for single file import init define let ... export
(define (init-references workspace-instance target-paths)
  (for-each
    (lambda (batch)
      (let ([paths (filter string? batch)])
        (if (workspace-threaded? workspace-instance)
          ;; Engine expiry temporarily unwinds with-mutex. Keep cancellation
          ;; deferred until serial clearing and all child analyses have finished.
          (call-with-workspace-cancellation-barrier workspace-instance
            (lambda ()
              (with-mutex (workspace-mutex workspace-instance)
                (let ([path+syntax-pairs
                    (map
                      (lambda (path)
                        (let* ([current-file-node (walk-file (workspace-file-node workspace-instance) path)]
                            [document (file-node-document current-file-node)]
                            [index-node-list (document-index-node-list document)]
                            [syntax-diagnoses
                              (filter (lambda (d) (string-prefix? "Syntax error:" (cadddr d)))
                                (document-diagnoses document))])
                          (document-diagnoses-set! document '())
                          (when (not (null? index-node-list))
                            (clear-references-for (car index-node-list)))
                          (cons path syntax-diagnoses)))
                      paths)])
                  (threaded-map
                    (lambda (pair)
                      (let* ([target-path (car pair)]
                          [syntax-diagnoses (cdr pair)]
                          [current-file-node (walk-file (workspace-file-node workspace-instance) target-path)]
                          [document (file-node-document current-file-node)])
                        (try
                          (private-init-references workspace-instance target-path syntax-diagnoses)
                          (except c
                            [(condition? c)
                              (append-new-diagnoses document
                                `(0 0 1 ,(string-append "Analysis error: "
                                    (with-output-to-string (lambda () (display-condition c))))
                                    "analysis" "analysis-error"))
                              '()]
                            [else
                              (append-new-diagnoses document
                                `(0 0 1 ,(string-append "Analysis error: "
                                    (with-output-to-string (lambda () (write c))))
                                    "analysis" "analysis-error"))
                              '()]))))
                    path+syntax-pairs)))))
          (begin
            (for-each
              (lambda (path)
                (let* ([current-file-node (walk-file (workspace-file-node workspace-instance) path)]
                    [document (file-node-document current-file-node)]
                    [index-node-list (document-index-node-list document)]
                    [syntax-diagnoses
                      (filter (lambda (d) (string-prefix? "Syntax error:" (cadddr d)))
                        (document-diagnoses document))])
                  (document-diagnoses-set! document '())
                  (when (not (null? index-node-list))
                    (clear-references-for (car index-node-list))
                    (private-init-references workspace-instance path syntax-diagnoses))))
              paths)))))
    target-paths))

(define (private-init-references workspace-instance target-path . maybe-syntax-diagnoses)
  (let* ([current-file-node (walk-file (workspace-file-node workspace-instance) target-path)]
      [document (file-node-document current-file-node)]
      [index-node-list (document-index-node-list document)]
      [syntax-diagnoses
        (if (null? maybe-syntax-diagnoses)
          (filter (lambda (d) (string-prefix? "Syntax error:" (cadddr d)))
            (document-diagnoses document))
          (car maybe-syntax-diagnoses))])
    ;(pretty-print 'test0) (pretty-print target-path)
    (step (workspace-file-node workspace-instance) (workspace-library-node workspace-instance) (workspace-file-linkage workspace-instance) document)
    (process-library-identifier-excluded-references document)
    (check-unused-imports document)
    (check-unused-local-variables document)
    ; (pretty-print 'test1)
    (if (workspace-type-inference? workspace-instance)
      (try
        (construct-substitutions-for document (workspace-library-node workspace-instance))
        (check-type-mismatches document)
        (except c
          [(or (string? c) (symbol? c))
            (append-new-diagnoses document `(0 0 2 ,(string-append "Type inference warning: " (if (string? c) c (symbol->string c))) "type" "type-inference-warning"))
            (warning 'init-warning0 target-path '(,c))]
          [(condition? c)
            (append-new-diagnoses document `(0 0 2 ,(string-append "Type inference warning: " (condition-message c)) "type" "type-inference-warning"))
            (warning 'init-warning1 target-path `(,(condition-who c) ,(condition-message c) ,(condition-irritants c)))]
          [else
            (error 'init-error target-path '())])))
    (document-diagnoses-set! document (append syntax-diagnoses (document-diagnoses document)))
    (document-refreshable?-set! document #f)))

(define (update-file-node-with-tail workspace-instance target-file-node text)
  (let* ([root-file-node (workspace-file-node workspace-instance)]
      [linkage (workspace-file-linkage workspace-instance)]
      [target-document (file-node-document target-file-node)]
      [root-library-node (workspace-library-node workspace-instance)]
      [old-library-identifiers-list (get-library-identifiers-list (file-node-document target-file-node) (workspace-top-environment workspace-instance))]
      [old-library-node-list
        (filter (lambda (item) (not (null? item)))
          (map (lambda (old-library-identifiers) (walk-library old-library-identifiers root-library-node))
            old-library-identifiers-list))]
      [new-index-nodes
        (begin
          (document-diagnoses-set! target-document '())
          (map
            (lambda (item) (init-index-node '() item))
            (source-file->annotations text (uri->path (document-uri target-document)) (consume-sps-auxiliary text) #t target-document (workspace-top-environment workspace-instance))))])
;;For old dependency
    (map (lambda (document) (document-refreshable?-set! document #t))
      (map (lambda (path) (file-node-document (walk-file root-file-node path))) (dedupe (get-reference-path-to linkage (file-node-path target-file-node)))))

    (document-text-set! target-document text)
    (document-line-length-vector-set! target-document (text->line-length-vector text))
    (document-index-node-list-set! target-document new-index-nodes)
    (document-refreshable?-set! target-document #t)

    (let ([new-library-identifiers-list (get-library-identifiers-list (file-node-document target-file-node) (workspace-top-environment workspace-instance))])
      (if (not (equal? new-library-identifiers-list old-library-identifiers-list))
        (begin
;; BEGIN: some file may change their library-identifier or even do not have library identifier, their should be process carefully.
          (for-each
            (lambda (old-library-node)
              (library-node-file-nodes-set!
                old-library-node
                (filter
                  (lambda (file-node)
                    (not (equal? (file-node-path target-file-node) (file-node-path file-node))))
                  (library-node-file-nodes old-library-node)))
              (if (and (null? (library-node-file-nodes old-library-node))
                  (null? (library-node-children old-library-node))
                  (not (null? (library-node-parent old-library-node))))
                (delete-library-node-from-tree old-library-node)))
            old-library-node-list)
;; END
          (for-each
            (lambda (library-identifiers)
              (make-library-node library-identifiers root-library-node target-file-node))
            new-library-identifiers-list)
          (workspace-file-linkage-set! workspace-instance (init-file-linkage root-file-node root-library-node (workspace-top-environment workspace-instance)))
;;For new dependency
          (map (lambda (document) (document-refreshable?-set! document #t))
            (map (lambda (path) (file-node-document (walk-file root-file-node path)))
              (dedupe (get-reference-path-to (workspace-file-linkage workspace-instance) (file-node-path target-file-node))))))))))

;; target-file-node<-[linkage]-other-file-nodes
(define (refresh-workspace-for workspace-instance target-file-node)
  (if (document-refreshable? (file-node-document target-file-node))
    (let* ([linkage (workspace-file-linkage workspace-instance)]
        [root-file-node (workspace-file-node workspace-instance)]
        [root-library-node (workspace-library-node workspace-instance)]
        [library-identifiers-list (get-library-identifiers-list (file-node-document target-file-node) (workspace-top-environment workspace-instance))])
      (if (null? library-identifiers-list)
        (let ([target-path (file-node-path target-file-node)])
          (workspace-undiagnosed-paths-set! workspace-instance
            (ordered-dedupe (merge string<? (workspace-undiagnosed-paths workspace-instance) (sort string<? `(,target-path))) string=?))
          (init-references workspace-instance `((,target-path))))
        (let* ([path
            (refresh-file-linkage&get-refresh-path
              linkage root-library-node target-file-node
              (document-index-node-list (file-node-document target-file-node))
              library-identifiers-list
              (workspace-top-environment workspace-instance))]
            [path-aheadof `(,@(list-ahead-of path (file-node-path target-file-node)) ,(file-node-path target-file-node))]
            [refreshable-path (filter (lambda (single) (document-refreshable? (file-node-document (walk-file root-file-node single)))) path-aheadof)]
            ;target-file-node may don't have library-identifiers-list
            [refreshable-batches (shrink-paths linkage refreshable-path)])
          (workspace-undiagnosed-paths-set! workspace-instance (ordered-dedupe (merge string<? (workspace-undiagnosed-paths workspace-instance) (sort string<? path)) string=?))
          (init-references workspace-instance refreshable-batches))))))

(define init-virtual-file-system
  (case-lambda
    [(path parent my-filter) (init-virtual-file-system path parent my-filter 'r6rs)]
    [(path parent my-filter top-environment)
      (if (my-filter path)
      (let* ([name (path->name path)]
          [folder? (file-directory? path)]
          [document
            (if folder?
              '()
              (init-document path top-environment))]
          [node (make-file-node path name parent folder? '() document)]
          [children (if folder?
              (map
                (lambda (p)
                  (init-virtual-file-system
                    (string-append path
                      (if (string-suffix? (string (directory-separator)) path)
                        ""
                        (string (directory-separator)))
                      p)
                    node
                    my-filter
                    top-environment))
                (directory-list path))
              '())])
        (file-node-children-set! node (filter (lambda (p) (not (null? p))) children))
        node)
      '())]))

(define attach-new-file
  (case-lambda
    [(path parent my-filter) (attach-new-file path parent my-filter 'r6rs)]
    [(path parent my-filter top-environment)
      (let ([f (walk-file parent path)])
        (cond
          [(not (my-filter path)) '()]
          [(not (file-exists? path)) '()]
          [(not (null? f)) f]
          [(file-node-folder? parent)
            (let ([maybe-parent
                  (find (lambda (child) (string-prefix? (file-node-path child) path))
                    (file-node-children parent))])
              (if maybe-parent
                (attach-new-file path maybe-parent my-filter top-environment)
                (let ([prefix-path
                      (find (lambda (p) (string-prefix? p path))
                        (map
                          (lambda (p) (string-append (file-node-path parent) (string (directory-separator)) p))
                          (directory-list (file-node-path parent))))])
                  (if prefix-path
                    (let ([new-node (init-virtual-file-system prefix-path parent my-filter top-environment)])
                      (file-node-children-set! parent `(,@(file-node-children parent) ,new-node))
                      (attach-new-file path new-node my-filter top-environment))
                    '()))))]
          [else
            (let* ([name (path->name path)]
                [document (init-document path top-environment)]
                [node (make-file-node path name parent #f '() document)])
              (file-node-children-set! parent `(,@(file-node-children parent) ,node))
              node)]))]))

(define (private:top-environment->meta-library top-environment)
  (case top-environment
    ['r7rs '(scheme base)]
    ['s7 '(s7)]
    ['goldfish '(s7)]
    ['fluent '(fluent)]
    [else '(chezscheme)]))

; Find the folder node for dir under node, creating folder nodes for directories that don't exist (yet). dir must be node's
; path or below it.
(define (private:ensure-folder-node node dir)
  (if (equal? (file-node-path node) dir)
    node
    (let ([child
          (find
            (lambda (child)
              (and (file-node-folder? child)
                (or (equal? (file-node-path child) dir)
                  (string-prefix? (string-append (file-node-path child) (string (directory-separator))) dir))))
            (file-node-children node))])
      (if child
        (private:ensure-folder-node child dir)
        (let* ([rest (substring dir (+ 1 (string-length (file-node-path node))) (string-length dir))]
            [name (let loop ([i 0])
                    (cond
                      [(= i (string-length rest)) rest]
                      [(char=? (string-ref rest i) (directory-separator)) (substring rest 0 i)]
                      [else (loop (+ i 1))]))]
            [new-node (make-file-node (string-append (file-node-path node) (string (directory-separator)) name) name node #t '() '())])
          (file-node-children-set! node `(,@(file-node-children node) ,new-node))
          (private:ensure-folder-node new-node dir))))))

; Register a document the client opened but that isn't in the workspace, typically a new buffer that hasn't been saved
; yet. Its content comes from the client, not the disk, and it bypasses the file filter because the client explicitly
; opened it. Returns the new file-node, or '() when path is outside the workspace root.
(define (attach-opened-document workspace-instance path text)
  (let* ([root-file-node (workspace-file-node workspace-instance)]
      [root-path (file-node-path root-file-node)]
      [top-environment (workspace-top-environment workspace-instance)])
    (cond
      [(not (string-prefix? (string-append root-path (string (directory-separator))) path)) '()]
      [(file-node? (walk-file root-file-node path)) (walk-file root-file-node path)]
      [else
        (let* ([parent (private:ensure-folder-node root-file-node (path-parent path))]
            [document (make-document (path->uri path) "" (find-meta (private:top-environment->meta-library top-environment) top-environment))]
            [node (make-file-node path (path->name path) parent #f '() document)])
          (file-node-children-set! parent `(,@(file-node-children parent) ,node))
          ; Index the client's text the same way an edit would: this tokenizes it, registers any library it defines and
          ; updates the file linkage.
          (update-file-node-with-tail workspace-instance node text)
          node)])))

; Drop a document registered by attach-opened-document once the client closes it without having saved it, so a
; discarded buffer's definitions and libraries don't linger. Folders that only existed for it are removed too. Files
; that exist on disk are left alone: the disk is authoritative again.
(define (detach-opened-document workspace-instance path)
  (let ([node (walk-file (workspace-file-node workspace-instance) path)])
    (when (and (file-node? node) (not (file-node-folder? node)) (not (file-exists? path)))
      ; Emptying the document unregisters any library it defined and refreshes its dependants.
      (update-file-node-with-tail workspace-instance node "")
      (shrink-file-linkage! (workspace-file-linkage workspace-instance) path)
      (let loop ([child node] [parent (file-node-parent node)])
        (file-node-children-set! parent (filter (lambda (sibling) (not (eq? sibling child))) (file-node-children parent)))
        (when (and (null? (file-node-children parent))
                (not (null? (file-node-parent parent)))
                (not (file-directory? (file-node-path parent))))
          (loop parent (file-node-parent parent)))))))

(define (private:document-imports-path? workspace-instance document target-path)
  (let ([root-library-node (workspace-library-node workspace-instance)]
      [top-environment (workspace-top-environment workspace-instance)])
    (find
      (lambda (index-node)
        (find
          (lambda (imported-path) (string=? imported-path target-path))
          (get-imported-libraries-from-index-node root-library-node index-node top-environment)))
      (document-index-node-list document))))

(define (private:refresh-new-file-importers workspace-instance target-file-node)
  (let ([target-path (file-node-path target-file-node)])
    (let walk ([current (workspace-file-node workspace-instance)])
      (if (file-node-folder? current)
        (for-each walk (file-node-children current))
        (let ([document (file-node-document current)])
          (when (and (not (eq? current target-file-node))
                  (private:document-imports-path? workspace-instance document target-path))
            (document-refreshable?-set! document #t)
            (refresh-workspace-for workspace-instance current)))))))

(define (attach-new-file-and-refresh workspace-instance path . maybe-text)
  (let ([body
          (lambda ()
            (let* ([root-file-node (workspace-file-node workspace-instance)]
                [root-library-node (workspace-library-node workspace-instance)]
                [top-environment (workspace-top-environment workspace-instance)]
                [already-attached? (not (null? (walk-file root-file-node path)))]
                [target-file-node
                  (attach-new-file path root-file-node (workspace-facet workspace-instance) top-environment)]
                [text (if (null? maybe-text) #f (car maybe-text))])
              (when (file-node? target-file-node)
                (unless already-attached?
                  (init-library-node target-file-node top-environment root-library-node))
                (when (and (string? text)
                        (not (string=? (document-text (file-node-document target-file-node)) text)))
                  (update-file-node-with-tail workspace-instance target-file-node text))
                (refresh-workspace-for workspace-instance target-file-node)
                (private:refresh-new-file-importers workspace-instance target-file-node))
              target-file-node))])
    (if (null? (workspace-mutex workspace-instance))
      (body)
      (with-mutex (workspace-mutex workspace-instance) (body)))))

(define (init-document path top-environment)
  (let ([uri (path->uri path)]
      [s (read-string path)]
      [meta-lib (private:top-environment->meta-library top-environment)])
    (cond
      [(string? s)
        (let ([d (make-document uri s (find-meta meta-lib top-environment))])
          (document-diagnoses-set! d '())
          (document-index-node-list-set! d (map (lambda (item) (init-index-node '() item)) (source-file->annotations s path (consume-sps-auxiliary s) #t d top-environment)))
          d)]
      [(eof-object? s)
        (make-document uri "" (find-meta meta-lib top-environment))]
      [else '()])))

(define init-library-node
  (case-lambda
    [(file-node) (init-library-node file-node 'r6rs (make-library-node '() '() '() '()) )]
    [(file-node top-environment) (init-library-node file-node top-environment (make-library-node '() '() '() '()))]
    [(file-node top-environment root-library-node)
      (if (file-node-folder? file-node)
        (for-each
          (lambda (child-node) (init-library-node child-node top-environment root-library-node))
          (file-node-children file-node))
        (let ([library-identifiers-list (get-library-identifiers-list (file-node-document file-node) top-environment)])
          (if (null? library-identifiers-list)
            (make-library-node '() root-library-node file-node)
            (map
              (lambda (library-identifiers) (make-library-node library-identifiers root-library-node file-node))
              library-identifiers-list))))
      root-library-node]))
)
