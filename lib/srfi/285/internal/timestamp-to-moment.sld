;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
(define-library (srfi 285 internal timestamp-to-moment)
  (import (scheme base)
          (srfi 285 internal define-checked)
          (srfi 285 internal utc-timestamp)
          (srfi 285 internal database)
          (srfi 285 internal mutex)
          (srfi 285 internal dst)
          (srfi 285 date)
          (srfi 288)
          (srfi 285 timezone))
  (export timestamp->moment timestamp-search)
  (include "timestamp-to-moment.scm"))
