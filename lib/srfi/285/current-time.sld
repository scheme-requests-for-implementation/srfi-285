;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 current-time)
  (import (scheme base)
          (srfi 285 timestamp)
          (srfi 285 timezone)
          (srfi 285 internal current-moment))
  (export current-moment
          current-utc-timestamp
          current-system-timestamp)
  (begin
    (define (current-utc-timestamp)
      (moment->timestamp (current-moment) utc-timezone))
    (define (current-system-timestamp)
      (moment->timestamp (current-moment) (system-timezone)))))