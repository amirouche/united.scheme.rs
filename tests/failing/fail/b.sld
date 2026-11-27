;; Imports (fail a). Expected: both checks fail, one by returning #f,
;; one by raising; the first is exported under a renamed name.
(define-library (fail b)
  (export (rename returns-false ~check-fail-b-false)
          ~check-fail-b-raise)
  (import (scheme base) (fail a))
  (begin
    (define (returns-false) (not (helper)))
    (define (~check-fail-b-raise) (error "expected failure"))))
