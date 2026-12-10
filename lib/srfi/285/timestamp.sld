;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 timestamp)
  (import (scheme base)
          (scheme case-lambda)
          (srfi 288)
          (srfi 285 date)
          (srfi 285 clock-time)
          (srfi 285 internal utc-timestamp)
          (srfi 285 internal moment-to-timestamp)
          (srfi 285 internal timestamp-to-moment)
          (srfi 285 internal moment)
          (srfi 285 internal utc-timestamp)
          (srfi 285 internal database)
          (srfi 285 internal define-checked)
          (srfi 285 tzdb)
          (srfi 285 time-delta)
          (srfi 285 timezone))
  (export timestamp-condition? condition-timestamp
          invalid-fold-error? invalid-timestamp-error?
          ambiguous-offset-error?
          ambiguous-offset-error:previous-offset
          ambiguous-offset-error:next-offset
          ambiguous-offset-error:previous-offset-is-dst?
          ambiguous-offset-error:next-offset-is-dst?

          make-timestamp
          date+clock-time->timestamp
          timestamp-in-timezone
          coerce-to-valid-timestamp
          moment->timestamp timestamp->moment

          valid-timestamp?

          timestamp->utc-posix-time
          posix-time->utc-timestamp
          timestamp->iso-8601

          timestamp?
          timestamp-timezone-offset
          timestamp-timezone-dst?
          timestamp-timezone
          timestamp-fold

          timestamp-date
          timestamp-ymd
          timestamp-year timestamp-month timestamp-day

          timestamp-clock-time
          timestamp-hour timestamp-minute timestamp-second
          timestamp-nanosecond
          timestamp-clock-values
          
          timestamp+ timestamp-difference)

  (include "timestamp.scm"))
