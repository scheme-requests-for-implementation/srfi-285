;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 internal dst)
  (import (scheme base) (scheme write)
          (srfi 285 date)
          (srfi 285 clock-time)
          (srfi 285 time-delta)
          (srfi 285 internal utc-timestamp)
          (srfi 285 internal define-checked)
          (srfi 285 internal moment)
          (srfi 288)
          (srfi 285 internal tzif)
          (srfi 285 internal tz)
          (srfi 285 internal database))
  (export dst-cursor dst-cursor?
          transitions-to-dst?
          next-cursor
          previous-cursor
          entry-here
          northern-hemisphere-dst-rules?)
  (include "dst.scm"))