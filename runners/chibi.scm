;; Check generator header for chibi-scheme; body: runners/generate.scm.
(import (scheme base)
        (scheme read)
        (scheme write)
        (scheme file)
        (scheme process-context))

(define %united-prelude
  '((scheme base) (scheme write) (scheme process-context)))

;; Make R7RS error objects readable in reports.
(define %united-describe
  '(define (%united-describe exception)
     (if (error-object? exception)
         (cons (error-object-message exception)
               (error-object-irritants exception))
         exception)))
