(library (scheme-langserver util time)
  (export current-time-ms)
  (import (chezscheme))

(define (current-time-ms)
  (let ([time (current-time)])
    (+ (* 1000 (time-second time))
      (div (time-nanosecond time) 1000000))))
)
