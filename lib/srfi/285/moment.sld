;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 moment)
  (import (srfi 285 internal moment))
  (export moment?
          moment=? moment<? moment<=?
          moment>? moment>=?
          moment-add-seconds
          moment-difference))
