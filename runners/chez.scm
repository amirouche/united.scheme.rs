;; Check generator header for Chez Scheme; body: runners/generate.scm.
;; Chez reads .sld exports here, but imports the R6RS .sls libraries
;; found in the same directories.
(import (chezscheme))

(define %united-prelude '((chezscheme)))

(define get-environment-variable getenv)

;; Make conditions readable in reports.
(define %united-describe
  '(define (%united-describe exception)
     (if (condition? exception)
         (call-with-string-output-port
          (lambda (port) (display-condition exception port)))
         exception)))
