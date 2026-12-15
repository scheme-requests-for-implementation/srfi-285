;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 internal database)
  (import (scheme base)
          (srfi 125)
          (srfi 128)
          (srfi 288)
          (srfi 285 internal mutex)
          (srfi 285 time-delta)
          (srfi 285 internal tz)
          (srfi 285 internal tzif)
          (srfi 285 internal discover-tzdb)
          (srfi 285 internal utc-timestamp)
          (srfi 285 internal current-moment)
          (srfi 285 internal moment)
          (scheme process-context)
          (scheme write)
          (srfi 285 internal define-checked))

  (export tzdb-entry tzdb-entry?
          tzdb-entry-moment-start
          tzdb-entry-moment-end
          tzdb-entry-local-timestamp-start
          tzdb-entry-local-timestamp-end
          tzdb-entry-offset
          tzdb-entry-dst?

          tzrule tzrule?
          tzrule-std-name
          tzrule-std-offset
          tzrule-dst-transition
          tzrule-dst-name
          tzrule-dst-offset
          tzrule-std-transition

          %make-tzdb-timezone tzdb-timezone?
          tzdb-timezone-name
          tzdb-timezone-offset-ranges
          set-tzdb-timezone-offset-ranges!
          tzdb-timezone-tzrule
          set-tzdb-timezone-tzrule!

          system-timezone-variable

          make-timezone-not-found-condition
          timezone-not-found-condition?
          timezone-not-found-condition:name
          tz-timezone
          tz-timezones
          reload-timezone-data!)
  (include "database.scm"))