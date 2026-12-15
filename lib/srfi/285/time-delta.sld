;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 time-delta)
  (import (scheme base) (scheme case-lambda)
          (srfi 285 internal define-checked)
          (srfi 288))
  (export time-delta?
          time-delta-years time-delta-months time-delta-weeks
          time-delta-days
          time-delta-hours time-delta-minutes time-delta-seconds
          time-delta-nanoseconds
          normalize-time-components-to-seconds
          normalize-time-components-to-hours
          years-delta months-delta weeks-delta days-delta
          hours-delta minutes-delta seconds-delta nanoseconds-delta
          time-delta+ time-delta-)
  (include "time-delta.scm"))