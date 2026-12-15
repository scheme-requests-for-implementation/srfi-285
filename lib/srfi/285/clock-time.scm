;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-FileCopyrightText: 2024-2026 Arvydas Silanskas
;;; SPDX-License-Identifier: MIT

(define-record-type <clock-time>
  (make-clock-time* hour minute second nanosecond)
  clock-time?
  (hour clock-time-hour)
  (minute clock-time-minute)
  (second clock-time-second)
  (nanosecond clock-time-nanosecond))

(define (hour? obj)
  (and (exact-integer? obj)
       (<= 0 obj 23)))

(define (minute? obj)
  (and (exact-integer? obj)
       (<= 0 obj 60)))

(define (second? obj)
  (and (exact-integer? obj)
       (<= 0 obj 60)))

(define (nanosecond? obj)
  (and (rational? obj)
       (exact? obj)
       (<= 0 obj #e1e9)))

(define-case-checked make-clock-time
  ((hour minute second)
   (make-clock-time hour minute second 0))
  (((hour hour?) (minute minute?) (second second?) (nanosecond nanosecond?))
   (make-clock-time* hour minute second nanosecond)))

(define-checked (clock-time-values (clock-time clock-time?))
  (values (clock-time-hour clock-time)
          (clock-time-minute clock-time)
          (clock-time-second clock-time)
          (clock-time-nanosecond clock-time)))

