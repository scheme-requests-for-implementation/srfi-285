;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 clock-time)
  (import (scheme base) (scheme case-lambda)
          (srfi 285 internal define-checked))
  (export clock-time? clock-time-values
          make-clock-time
          clock-time-hour clock-time-minute clock-time-second
          clock-time-nanosecond)
  (include "clock-time.scm"))