;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
(define-library (srfi 285 internal utc-timestamp)
  (import (scheme base)
          (srfi 285 date)
          (srfi 285 clock-time)
          (srfi 285 time-delta)
          (srfi 285 internal moment)
          (srfi 285 internal define-checked)
          (srfi 288))
  (export make-timestamp* timestamp?
          timestamp-date timestamp-clock-time
          timestamp-timezone timestamp-fold

          utc-offset-timezone utc-offset-timezone?
          utc-offset-timezone-delta
          utc-offset-timezone-name

          utc-timezone gmt-timezone

          timestamp-ymd
          timestamp-year timestamp-month timestamp-day
          timestamp-clock-values
          timestamp-hour timestamp-minute timestamp-second
          timestamp-nanosecond

          make-utc-timestamp
          moment->utc-timestamp
          utc-timestamp->moment
          posix-time->utc-timestamp
          utc-timestamp+)
  (include "utc-timestamp.scm"))
