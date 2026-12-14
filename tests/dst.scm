;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
;;;
;;; This test requires that Europe/Vilnius and Australia/ACT
;;; has a TZif footer.
;;;
;;; To test, run something like:
;;; TZPATH=$(pwd)/tzdb csi -s dst.scm

(import (scheme base)
        (srfi 64)
        (srfi 285 timestamp)
        (srfi 285 date)
        (srfi 285 clock-time)
        (srfi 285 time-delta)
        (srfi 285 timezone)
        (srfi 285 tzdb))

(test-begin "POSIX TZ string DST transition tests")

(define lt-dst-transition
  (make-date 3000 3 (last-in-month 3000 3 7)))
(define lt-std-transition
  (make-date 3000 3 (last-in-month 3000 10 7)))
(define lt-tz (tz-timezone "Europe/Vilnius"))

(test-group "Northern DST transition"
  (let ((ts1 (date+clock-time->timestamp lt-dst-transition
                                         (make-clock-time 2 0 0)
                                         lt-tz
                                         0)))
    (test-equal "Year 3000 in North begins in STD"
                2
                (time-delta-hours
                 (timestamp-timezone-offset ts1))))
  
  (let ((ts1 (date+clock-time->timestamp lt-dst-transition
                                         (make-clock-time 4 0 0)
                                         lt-tz
                                         0)))
    (test-equal "Year 3000 offset in DST"
                3
                (time-delta-hours
                 (timestamp-timezone-offset ts1))))
  
  (test-assert
   "Time skip in Northern DST transition"
   (guard (x (else (ambiguous-offset-error? x)))
     (date+clock-time->timestamp lt-dst-transition
                                 (make-clock-time 3 0 0)
                                 lt-tz
                                 0)
      #f))
  
  (test-equal
   "Year 3000 Northern STD transition"
   3
   (let ((ts1 (date+clock-time->timestamp lt-std-transition
                                          (make-clock-time 3 0 0)
                                          lt-tz
                                          0)))
      (time-delta-hours (timestamp-timezone-offset ts1))))
  
  (test-equal
   "Year 3000 Northern STD transition, folded"
   2
   (let ((ts1 (date+clock-time->timestamp lt-std-transition
                                          (make-clock-time 3 0 0)
                                          lt-tz
                                          1)))
      (time-delta-hours (timestamp-timezone-offset ts1)))))

(define act-std-transition
  (make-date 3000 4 (nth-in-month 3000 4 7 1)))
(define act-dst-transition
  (make-date 3000 10 (nth-in-month 3000 10 7 1)))
(define act-tz (tz-timezone "Australia/ACT"))
(define (make-act-timestamp date h m s fold)
  (date+clock-time->timestamp date (make-clock-time h m s)
                              act-tz fold))

(test-group "Southern DST transition"
  (let ((ts1 (make-act-timestamp act-dst-transition
                                 1 0 0
                                 0)))
    (test-equal "Southern Hemisphere before DST transition"
                10
                (time-delta-hours (timestamp-timezone-offset ts1))))
  (test-assert
   "Skips time during DST transition"
   (guard (x (else (ambiguous-timestamp-error? x)))
     (make-act-timestamp act-dst-transition 2 0 0 0)
     #f))
  (test-equal "Offset during DST"
              11
              (time-delta-hours
               (timestamp-timezone-offset
                (make-act-timestamp act-dst-transition
                                    3 0 0
                                    0))))
  (test-equal "Before transition to STD"
              11
              (time-delta-hours
               (timestamp-timezone-offset
                (make-act-timestamp act-std-transition
                                    2 0 0
                                    0))))
  (test-equal "After transition to STD, folded"
              10
              (time-delta-hours
               (timestamp-timezone-offset
                (make-act-timestamp act-std-transition
                                    2 0 0
                                    1))))
)


(test-end)
