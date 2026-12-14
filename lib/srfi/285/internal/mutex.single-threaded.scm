;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define recursive-reads 0)

;;; R7RS says that the effect of invoking a continuation in the before
;;; or after thunk is "unspecified." R5RS calls it "undefined." I
;;; assume that these are equivalent to "an error" and that anything
;;; can happen.
;;;
;;; I believe calling `emergency-exit` in this case is well defined.
;;; This is an extreme solution but I think is better for the sample
;;; implementation to do.
;;;
;;; Implementations should raise an exception that is caught by the
;;; exception handler in place at the time of the call to
;;; `reading-tzdb`.

(define (reading-tzdb thunk)
  (let ((already-entered? #f))
    (dynamic-wind
      (lambda ()
        (when already-entered?
          (display "Reentering reading-tzdb! Aborting!"
                   (current-error-port))
          (emergency-exit 1))
        (set! already-entered? #t)
        (set! recursive-reads (+ 1 recursive-reads)))
      thunk
      (lambda ()
        (set! recursive-reads (- recursive-reads 1))))))

(define (accessing-cache thunk)
  (thunk))

(define (maybe-writing-tzdb thunk)
  (when (zero? recursive-reads)
    (thunk)))
