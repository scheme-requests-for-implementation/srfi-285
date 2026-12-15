;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 timezone)
  (import (scheme base)
          (srfi 285 internal define-checked)
          (srfi 285 internal database)
          (srfi 285 internal mutex)
          (srfi 285 internal utc-timestamp))
  (export timezone?
          utc-timezone
          utc-offset-timezone
          timezone-tzdb-name
          system-timezone)
  (begin
    (define (timezone? x)
      (or (utc-offset-timezone? x)
          (tzdb-timezone? x)))
    (define (system-timezone)
      (reading-tzdb
        (lambda ()
          system-timezone-variable)))
    (define-checked (timezone-tzdb-name (tz timezone?))
      (if (utc-offset-timezone? tz)
          (utc-offset-timezone-name tz)
          (tzdb-timezone-name tz)))))
