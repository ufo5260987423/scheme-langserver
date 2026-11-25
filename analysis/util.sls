(library (scheme-langserver analysis util)
  (export 
    do-nothing
    get-nearest-ancestor-library-identifier)
  (import 
    (chezscheme) 
    
    (ufo-match)

    (scheme-langserver virtual-file-system index-node)
    (scheme-langserver virtual-file-system document))

(define (do-nothing . _) (void))

(define (get-nearest-ancestor-library-identifier index-node)
    (if (null? index-node)
        '()
        (match (annotation-stripped (index-node-datum/annotations index-node))
            [('library (name **1) :_ ... ) name]
            [('define-library (name **1) :_ ... ) name]
            [else (get-nearest-ancestor-library-identifier (index-node-parent index-node))])))
)
