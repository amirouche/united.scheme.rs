;; Appended to the program written by runners/generate.scm, which
;; defines %united-scheme and %united-checks: a list of
;; (LIBRARY NAME THUNK). Portable across R7RS and R6RS (Chez).

(define %united-passed 0)
(define %united-failed 0)

(define (%united-run check)
  (let* ((library (car check))
         (name (cadr check))
         (thunk (car (cddr check)))
         ;; #t, or why it failed: (raised OBJECT) or (returned #f).
         (result (guard (exception
                         (#t (list "raised" (%united-describe exception))))
                   (if (thunk) #t (list "returned" #f))))
         (ok (eq? result #t)))
    (if ok
        (set! %united-passed (+ %united-passed 1))
        (set! %united-failed (+ %united-failed 1)))
    (display (if ok "PASS " "FAIL "))
    (write library)
    (display " ")
    (write name)
    (newline)
    (unless ok
      (display "     ")
      (display (car result))
      (display ": ")
      (write (cadr result))
      (newline))))

(display "* ")
(display %united-scheme)
(newline)
(for-each %united-run %united-checks)
(when (null? %united-checks)
  (display "FAIL no ~check- exports found")
  (newline))
(display "  ")
(display %united-passed)
(display " passed, ")
(display %united-failed)
(display " failed")
(newline)
(exit (if (and (= %united-failed 0) (> %united-passed 0)) 0 1))
