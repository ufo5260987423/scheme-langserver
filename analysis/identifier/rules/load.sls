(library (scheme-langserver analysis identifier rules load)
  (export 
    load-process
    include-process)
  (import 
    (chezscheme) 
    (ufo-match-steer)

    (scheme-langserver util path)

    (scheme-langserver analysis util)
    (scheme-langserver analysis identifier reference)

    (scheme-langserver virtual-file-system index-node)
    (scheme-langserver virtual-file-system document)
    (scheme-langserver virtual-file-system file-node))

(define (load-process root-file-node root-library-node document index-node)
  (private:file-reference-process 'load root-file-node root-library-node document index-node))

(define (include-process root-file-node root-library-node document index-node)
  (if (private:library-include? index-node)
    (private:file-reference-process 'include root-file-node root-library-node document index-node)
    '()))

(define (private:library-include? index-node)
  (let ([parent (index-node-parent index-node)])
    (if (null? parent)
      #f
      (match-index-node parent
        [('library . rest) #t]
        [else #f]))))

(define (private:file-reference-process form root-file-node root-library-node document index-node)
  (let* ([library-identifier (get-nearest-ancestor-library-identifier index-node)]
      [parent-index-node (index-node-parent index-node)]
      [current-absolute-path (uri->path (document-uri document))]
      [source (symbol->string form)])
    (match-index-node index-node
      [(:_ (:= index-node-expression (? string? path)))
        (let ([target-file-node 
              (cond
                [(path-absolute? path) (walk-file root-file-node path)]
                [(equal? ".." (path-first path)) (walk-file root-file-node (string-append (path-parent (path-parent current-absolute-path)) "/" (path-rest path)))]
                [else (walk-file root-file-node (string-append (path-parent current-absolute-path) "/" path))])])
          (if (null? target-file-node)
            (append-new-diagnoses document `(,(index-node-start index-node) ,(index-node-end index-node) 2 ,(string-append "Fail to find file: " path) ,source ,(string-append source "-file-not-found")))
            (begin 
              (index-node-import-file-nodes-set! index-node `(,target-file-node))
              (let* ([target-document (file-node-document target-file-node)]
                  [references 
                    (if (null? library-identifier)
                      (document-ordered-reference-list target-document)
                      (map 
                        (lambda (reference) 
                          (make-identifier-reference
                            (identifier-reference-identifier reference)
                            (identifier-reference-document reference)
                            (identifier-reference-index-node reference)
                            (identifier-reference-initialization-index-node reference)
                            library-identifier
                            (identifier-reference-type reference)
                            (identifier-reference-parents reference)
                            (identifier-reference-type-expressions reference)))
                        (document-ordered-reference-list target-document)))])
                (append-references-into-ordered-references-for document parent-index-node references)))))]
      [else '()])))
)
