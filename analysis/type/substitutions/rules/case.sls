(library (scheme-langserver analysis type substitutions rules case)
  (export case-process)
  (import 
    (chezscheme) 
    (ufo-match-steer)

    (scheme-langserver virtual-file-system index-node))

(define (case-process document index-node)
  (match-index-node index-node
    [(:_ expr clauses **1)
      (for-each
        (lambda (clause) (private-clause-process expr index-node clause))
        clauses)]
    [else '()]))

(define (private-clause-process expr root-index-node clause-index-node)
  (match-index-node clause-index-node
    [(keys :_ ... return)
      (match-index-node keys
        [(key ...)
          (for-each
            (lambda (key) (extend-index-node-substitution-list expr key))
            key)]
        [else '()])
      (extend-index-node-substitution-list root-index-node return)
      (extend-index-node-substitution-list return root-index-node)]
    [else '()]))
)
