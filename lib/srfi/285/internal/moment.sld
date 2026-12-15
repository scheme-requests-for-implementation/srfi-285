;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 internal moment)
  (import (scheme base) (scheme case-lambda)
          (srfi 285 internal define-checked)
          (srfi 285 time-delta))
  (export make-moment* moment-second moment-nanosecond
          moment?
          moment=? moment<? moment<=?
          moment>? moment>=?
          moment-add-seconds
          moment-difference)
  (include "moment.scm"))