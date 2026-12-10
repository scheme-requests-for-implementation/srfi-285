;;; SPDX-FileCopyrightText: 2024-2026 Arvydas Silanskas
;;; SPDX-License-Identifier: MIT
;;; SPDX-FileCopyrightText: 2026 Peter McGoron

(define-record-type <dt>
  (make-delta years months weeks days hours minutes seconds nanoseconds)
  time-delta?
  (years time-delta-years)
  (months time-delta-months)
  (weeks time-delta-weeks)
  (days time-delta-days)
  (hours time-delta-hours)
  (minutes time-delta-minutes)
  (seconds time-delta-seconds)
  (nanoseconds time-delta-nanoseconds))

(define-checked (years-delta (v exact-integer?))
    (make-delta v 0 0 0 0 0 0 0))
(define-checked (months-delta (v exact-integer?))
    (make-delta 0 v 0 0 0 0 0 0))
(define-checked (weeks-delta (v exact-integer?))
    (make-delta 0 0 v 0 0 0 0 0))
(define-checked (days-delta (v exact-integer?))
    (make-delta 0 0 0 v 0 0 0 0))
(define-checked (hours-delta (v exact-integer?))
    (make-delta 0 0 0 0 v 0 0 0))
(define-checked (minutes-delta (v exact-integer?))
    (make-delta 0 0 0 0 0 v 0 0))
(define-checked (seconds-delta (v exact-integer?))
    (make-delta 0 0 0 0 0 0 v 0))
(define-checked (nanoseconds-delta (v exact-integer?))
    (make-delta 0 0 0 0 0 0 0 v))

(define (roll-over-component smaller greater smaller-limit)
  (if (negative? smaller)
      (do ((smaller smaller (+ smaller smaller-limit))
           (greater greater (- greater 1)))
          ((not (negative? smaller))
           (values smaller greater)))
      (do ((smaller smaller (- smaller smaller-limit))
           (greater greater (+ greater 1)))
          ((< smaller smaller-limit)
           (values smaller greater)))))

(define-checked (normalize-time-components-to-seconds (delta time-delta?))
  (let*-values (((seconds) (+ (* 60 60 (time-delta-hours delta))
                              (* 60 (time-delta-minutes delta))
                              (time-delta-seconds delta)))
                ((nanoseconds seconds)
                 (roll-over-component (time-delta-nanoseconds delta)
                                      seconds
                                      #e1e9)))
  (define (remake seconds nanoseconds)
    (make-delta (time-delta-years delta)
                (time-delta-months delta)
                (time-delta-weeks delta)
                (time-delta-days delta)
                0
                0
                seconds
                nanoseconds))
  (cond
    ((and (negative? seconds) (positive? nanoseconds))
     (remake (+ seconds 1) (- nanoseconds #e1e9)))
    (else (remake seconds nanoseconds)))))

(define-checked (normalize-time-components-to-hours (delta time-delta?))
  (let ((delta (normalize-time-components-to-seconds delta)))
    (let*-values (((minutes seconds) (truncate/ (time-delta-seconds delta)
                                                60))
                  ((hours minutes) (truncate/ minutes 60)))
      (make-delta
       (time-delta-years delta)
       (time-delta-months delta)
       (time-delta-weeks delta)
       (time-delta-days delta)
       hours
       minutes
       seconds
       (time-delta-nanoseconds delta)))))

(define (time-delta+ . dts)
    (define (sum-component getter)
      (let loop ((sum 0) (dts dts))
        (if (null? dts)
            sum
            (loop (+ sum (getter (car dts)))
                  (cdr dts)))))
    (for-each (lambda (obj)
                (unless (time-delta? obj)
                    (assertion-violation
                     'time-delta+
                     "not a time-delta"
                      obj)))
               dts)
    (make-delta
     (sum-component time-delta-years)
     (sum-component time-delta-months)
     (sum-component time-delta-weeks)
     (sum-component time-delta-days)
     (sum-component time-delta-hours)
     (sum-component time-delta-minutes)
     (sum-component time-delta-seconds)
     (sum-component time-delta-nanoseconds)))

(define time-delta-
  (case-lambda
    ((dt)
     (unless (time-delta? dt)
         (assertion-violation 'time-delta-
                              "not a time-delta"
                              dt))
     (make-delta
      (- (time-delta-years dt))
      (- (time-delta-months dt))
      (- (time-delta-weeks dt))
      (- (time-delta-days dt))
      (- (time-delta-hours dt))
      (- (time-delta-minutes dt))
      (- (time-delta-seconds dt))
      (- (time-delta-nanoseconds dt))))
    ((x . rest) (apply time-delta+ x (map time-delta- rest)))))
