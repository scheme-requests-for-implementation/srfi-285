;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define reader-mutex (make-mutex "tzdb read"))
(define writer-mutex (make-mutex "tzdb write"))
(mutex-specific-set! reader-mutex 0)

;;; NOTE: This implementation invokes continuations in the before thunk
;;; of a procedure. This is well-defined in SRFI 18. In particular:
;;;
;;; >  During the call to each required dynamic-wind before and after
;;; > thunk, the dynamic environment and the dynamic-wind stack in
;;; > effect when the corresponding dynamic-wind was executed are
;;; > reinstated.
;;;
;;; Hence, the exception handler that catches this `error` object is the
;;; exception handler in place when `reading-tzdb` was installed.

(define (reading-tzdb thunk)
  ;; Acquire a reader mutex for reading the TZDB.
  ;; Reader mutex is recursive.
  (let ((already-entered? #f))
    (dynamic-wind
      (lambda ()
        (when already-entered?
          (error "Already exited reading tzdb"))
        (set! already-entered? #t)
        (mutex-lock! reader-mutex)
        (let ((n (mutex-specific reader-mutex)))
          (mutex-specific-set! reader-mutex (+ n 1))
          (when (= n 0)
            (mutex-lock! writer-mutex))
          (mutex-unlock! reader-mutex)))
      thunk
      (lambda ()
        (mutex-lock! reader-mutex)
        (let ((n (mutex-specific reader-mutex)))
          (mutex-specific-set! reader-mutex (- n 1))
          (when (= n 1)
            (mutex-unlock! writer-mutex))
          (mutex-unlock! reader-mutex))))))

(define cache-mutex (make-mutex "cache mutex"))

(define (accessing-cache thunk)
  ;; A simple mutex for writing to the cache, which should not block reading
  ;; threads.
  ;;
  ;; Since this is only used internally, there is no error checking.
  (reading-tzdb
   (lambda ()
     (mutex-lock! cache-mutex)
     (dynamic-wind
       (lambda () #f)
       thunk
       (lambda () (mutex-unlock! cache-mutex))))))

(define (maybe-writing-tzdb thunk)
  ;; Like write-tzdb, except that it does nothing when the current thread
  ;; has a read lock.
  (unless (eq? (mutex-state reader-mutex) (current-thread))
    (mutex-lock! writer-mutex)
    (mutex-lock! cache-mutex)
    (dynamic-wind
     (lambda () #f)
     thunk
     (lambda () (mutex-unlock! writer-mutex)
                (mutex-unlock! cache-mutex)))))
