;; Check generator, shared body. runners/SCHEME.scm comes first and
;; provides the imports, plus:
;;   %united-prelude   the import sets the generated program starts with
;;   %united-describe  a definition of (%united-describe exception),
;;                     returning something readable to `write`
;;
;; Input, from environment variables rather than arguments, which not
;; every Scheme can pass to a program:
;;   UNITED_CHECK_LABEL      shown in the report, e.g. chibi@stable
;;   UNITED_CHECK_LIBRARIES  file holding .sld paths as Scheme strings
;;   UNITED_CHECK_OUTPUT     where to write the program; runners/harness.scm
;;                           is appended to it afterwards
;;
;; Every define-library export whose name starts with ~check- is a
;; check: a thunk that fails by raising, or by returning #f.

(define (%united-filter keep? objects)
  (let loop ((objects objects) (out '()))
    (cond ((null? objects) (reverse out))
          ((keep? (car objects)) (loop (cdr objects) (cons (car objects) out)))
          (else (loop (cdr objects) out)))))

(define (%united-check-name? object)
  (and (symbol? object)
       (let ((name (symbol->string object)))
         (and (>= (string-length name) 7)
              (string=? "~check-" (substring name 0 7))))))

;; The external name of an export spec: NAME or (rename INTERNAL NAME).
(define (%united-export-name spec)
  (cond ((symbol? spec) spec)
        ((and (pair? spec) (eq? (car spec) 'rename)
              (pair? (cdr spec)) (pair? (cddr spec)))
         (car (cddr spec)))
        (else #f)))

(define (%united-library-checks form)
  (let loop ((declarations (cddr form)) (out '()))
    (cond ((null? declarations) out)
          ((and (pair? (car declarations)) (eq? (car (car declarations)) 'export))
           (loop (cdr declarations)
                 (append out
                         (%united-filter %united-check-name?
                                         (map %united-export-name
                                              (cdr (car declarations)))))))
          (else (loop (cdr declarations) out)))))

(define (%united-read-all filename)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((out '()))
        (let ((form (read port)))
          (if (eof-object? form)
              (reverse out)
              (loop (cons form out))))))))

(define (%united-library? form)
  (and (pair? form)
       (eq? (car form) 'define-library)
       (pair? (cdr form))
       (pair? (cddr form))))

;; ((NAME CHECK ...) ...) for every library that exports checks.
(define (%united-collect filenames)
  (let loop ((forms (apply append (map %united-read-all filenames)))
             (out '()))
    (cond ((null? forms) (reverse out))
          ((%united-library? (car forms))
           (let ((checks (%united-library-checks (car forms))))
             (loop (cdr forms)
                   (if (null? checks)
                       out
                       (cons (cons (cadr (car forms)) checks) out)))))
          (else (loop (cdr forms) out)))))

(define (%united-prefixed index name)
  (string->symbol
   (string-append "%united-" (number->string index) "-" (symbol->string name))))

(define (%united-generate label libraries)
  (let loop ((libraries libraries) (index 0) (imports '()) (checks '()))
    (if (null? libraries)
        (list
         ;; A single import form: R6RS programs (Chez) allow only one.
         (cons 'import (append %united-prelude (reverse imports)))
         %united-describe
         (list 'define '%united-scheme label)
         (list 'define '%united-checks (cons 'list (reverse checks))))
        (let* ((name (car (car libraries)))
               (names (cdr (car libraries)))
               (prefix (string->symbol
                        (string-append "%united-" (number->string index) "-"))))
          (loop (cdr libraries)
                (+ index 1)
                ;; No (only ...): chibi rejects it on renamed exports.
                (cons (list 'prefix name prefix) imports)
                (append (reverse
                         (map (lambda (check)
                                (list 'list
                                      (list 'quote name)
                                      (list 'quote check)
                                      (%united-prefixed index check)))
                              names))
                        checks))))))

(let* ((label (get-environment-variable "UNITED_CHECK_LABEL"))
       (filenames (%united-read-all
                   (get-environment-variable "UNITED_CHECK_LIBRARIES")))
       (output (get-environment-variable "UNITED_CHECK_OUTPUT")))
  (call-with-output-file output
    (lambda (port)
      (for-each (lambda (form) (write form port) (newline port))
                (%united-generate label (%united-collect filenames))))))
