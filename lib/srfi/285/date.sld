;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 date)
  (import (scheme base)
          (srfi 285 internal define-checked)
          (srfi 288)
          (srfi 285 time-delta))
  (export make-date date? date-ymd
          date-year date-month date-day
          date->iso-8601
          date-iso-week date-iso-week-year date-iso-weekday
          date->mjd mjd->date
          date->rata-die rata-die->date
          date=? date<? date<=? date>? date>=?
          day-name->weekday
          leap-year? first-in-month last-in-month nth-in-month
          date+ date-difference)
  (include "date.scm"))