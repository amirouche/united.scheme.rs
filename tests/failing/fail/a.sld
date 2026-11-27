;; Expected: ~check-fail-a-ok passes.
(define-library (fail a)
  (export ~check-fail-a-ok helper)
  (import (scheme base))
  (begin
    (define (helper) #t)
    (define (~check-fail-a-ok) (helper))))
