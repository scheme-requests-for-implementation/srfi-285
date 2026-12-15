;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 tzdb)
  (import (srfi 285 internal database) (srfi 285 internal mutex))
  (export reload-timezone-data!
          tz-timezone tz-timezones
          reading-tzdb))
