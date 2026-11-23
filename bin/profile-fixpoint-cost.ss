#!/usr/bin/env scheme-script
;; Whole-workspace init timing with type inference ON.
;; Usage: scheme --script bin/profile-fixpoint-cost.ss [basic|advance]
#!r6rs

(import
  (chezscheme)
  (scheme-langserver analysis workspace)
  (scheme-langserver analysis type substitutions generator))

(define (ms)
  (let ([t (current-time)])
    (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))

(let* ([args (command-line-arguments)]
    [mode (if (null? args) 'basic (string->symbol (car args)))])
  (when (or (> (length args) 1) (not (memq mode '(basic advance))))
    (display "Usage: scheme --script bin/profile-fixpoint-cost.ss [basic|advance]\n")
    (exit 1))
  (let ([t0 (ms)])
    (parameterize ([type-inference-advanced? (eq? mode 'advance)])
      (init-workspace (current-directory) 'akku 'r6rs #f #t))
    (printf "init-workspace (~a): ~a ms~n" mode (- (ms) t0))))
