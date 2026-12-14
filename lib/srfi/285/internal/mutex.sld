;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT
(define-library (srfi 285 internal mutex)
  (import (scheme base))
  (export reading-tzdb accessing-cache maybe-writing-tzdb)
  (cond-expand
    (srfi-285-multithreading
     (import (srfi 18))
     (include "mutex.srfi-18.scm"))
    (else
     (import (scheme process-context) (scheme write))
     (include "mutex.single-threaded.scm"))))
