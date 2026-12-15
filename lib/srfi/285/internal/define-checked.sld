;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
(define-library (srfi 285 internal define-checked)
  (import (scheme base) (scheme case-lambda) (srfi 288))
  (export define-checked define-case-checked :)
  (cond-expand
    (chicken (import (chicken type)))
    (else (begin (define-syntax : (syntax-rules () ((_ . rest) (begin)))))))
  (cond-expand
    ((library (srfi 253))
     (import (srfi 253))
     (begin
       (define-syntax define-case-checked
         (syntax-rules ()
           ((_ name clauses ...)
            (define name (case-lambda-checked clauses ...)))))))
    (else
      (begin
        (define-syntax %define-case-checked
          (syntax-rules ()
            ((_ "loop clause" etc ((a1 p1) a2 ...)
                                  (checks ...)
                                  (names ...))
             (%define-case-checked "loop clause"
                                   etc
                                   (a2 ...)
                                   (checks ... (p1 a1))
                                   (names ... a1)))
            ((_ "loop clause" etc (a1 a2 ...)
                                  (checks ...)
                                  (names ...))
             (%define-case-checked "loop clause"
                                   etc
                                   (a2 ...)
                                   (checks ...)
                                   (names ... a1)))
            ((_ "loop clause" (name rest (body ...) (acc ...))
                              ()
                              ((predicate argument) ...)
                              (names ...))
             (%define-case-checked "check for more"
                                   (name rest (acc ...
                                               ((names ...)
                                                (unless (predicate argument)
                                                  (assertion-violation
                                                   (quote name)
                                                   (string-append
                                                    "incorrect type for "
                                                    (symbol->string
                                                     (quote argument)))
                                                   argument))
                                                ...
                                                (let () body ...))))))
            ((_ "check for more" (name () (acc ...)))
             (define name (case-lambda acc ...)))
            ((_ "check for more" (name ((args body ...) c2 ...) acc))
             (%define-case-checked "loop clause"
                                   (name (c2 ...) (body ...) acc)
                                   args
                                   () ()))))
        (define-syntax define-case-checked
          (syntax-rules ()
            ((_ name (clause1 body1 ...) rest ...)
             (%define-case-checked "loop clause"
                                   (name (rest ...) (body1 ...) ())
                                   clause1
                                   () ()))))
        (define-syntax define-checked
          (syntax-rules ()
            ((_ (name . checks) body ...)
             (define-case-checked name (checks body ...)))))))))
