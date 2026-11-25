(library (scheme-langserver analysis top-environment)
  (export
    default-top-environment
    top-environment?
    parse-top-environment
    normalize-top-environment
    top-environment-meta-library
    top-environment-library-form
    top-environment-r7rs-syntax?)
  (import (chezscheme))

(define default-top-environment 'r6rs)

(define (top-environment? value)
  (and (memq value '(r6rs r7rs s7 fluent)) #t))

(define (parse-top-environment value)
  (and (string? value)
    (cond
      [(string-ci=? value "r6rs") 'r6rs]
      [(string-ci=? value "r7rs") 'r7rs]
      [(or (string-ci=? value "s7") (string-ci=? value "goldfish")) 's7]
      [(string-ci=? value "fluent") 'fluent]
      [else #f])))

(define (normalize-top-environment value)
  (cond
    [(eq? value 'goldfish) 's7]
    [(top-environment? value) value]
    [(string? value)
      (or (parse-top-environment value)
        (assertion-violation 'normalize-top-environment "unsupported top environment" value))]
    [else (assertion-violation 'normalize-top-environment "unsupported top environment" value)]))

(define (top-environment-meta-library top-environment)
  (case (normalize-top-environment top-environment)
    [(r7rs) '(scheme base)]
    [(s7) '(s7)]
    [(fluent) '(fluent)]
    [else '(chezscheme)]))

(define (top-environment-library-form top-environment)
  (case (normalize-top-environment top-environment)
    [(r7rs s7) 'define-library]
    [else 'library]))

(define (top-environment-r7rs-syntax? top-environment)
  (and (memq (normalize-top-environment top-environment) '(r7rs s7)) #t))
)
