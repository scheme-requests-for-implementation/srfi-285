;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 internal current-moment)
  (import (scheme base) (srfi 285 internal moment))
  (export current-moment)
  (cond-expand
    (gauche
     (import (gauche base))
     (begin
       (define (current-moment)
         (let-values (((seconds microseconds)
                       (sys-gettimeofday)))
           (make-moment* seconds (* microseconds 1000))))))
    (chicken
     (import (chicken time))
     (begin
       (define (current-moment)
         (make-moment* (current-seconds) 0))))
    (else
     (import (scheme time))
     ;; FIXME
     (begin
       (define (current-moment)
         ;; Approximate compensation for leap seconds.
         (let* ((approx (- (current-second) 37))
                (s (exact (floor approx)))
                (ns (exact (round (* (- approx s) #e1e9)))))
           (make-moment* s ns)))))))
