;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Converting POSIX TZ string data into Scheme dates and clock-times.
;;;
;;; See <https://pubs.opengroup.org/onlinepubs/9699919799/basedefs/V1_chap08.html#tag_08>
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (convert-tzstring-day-to-iso day)
  (if (= day 0)
      7 ; Sunday
      (- day 1)))

(define (date+days date days)
  (rata-die->date (+ (date->rata-die date) days)))

(define (tz-julian-without-leap-day->date year date)
  (let ((ordinal (tz-julian-without-leap-day:date date)))
    (if (<= ordinal 59)
        (date+days (make-date year 1 1) ordinal)
        (date+days (make-date year 3 1) (- ordinal 60)))))

(define (tz-month-week-day->date year date)
  (let* ((week (tz-month-week-day:week date))
         (month (tz-month-week-day:month date))
         (day (convert-tzstring-day-to-iso
               (tz-month-week-day:day date))))
    (if (= week 5) ; last week
        (make-date year month (last-in-month year month day))
        (make-date year month (nth-in-month year month day week)))))

(define-checked (tzstring-transition (year exact-integer?)
                                     (change tz-transition?)
                                     (offset time-delta?))
  ;; Convert TZ string transition information into the date and clock-time
  ;; of the transition, in the local timezone.
  (let* ((date (tz-transition-date change))
         (time (tz-transition-time change))
         (time
          (make-clock-time (tz-offset-hour time)
                           (tz-offset-minute time)
                           (tz-offset-second time))))
    (define (make date)
      (make-timestamp* date time (utc-offset-timezone offset) 0))
    (cond
      ((tz-julian-with-leap-day? date)
       (make (date+days (make-date year 1 1)
                        (tz-julian-with-leap-day:date date))))
      ((tz-julian-without-leap-day? date)
       (make (tz-julian-without-leap-day->date year date)))
      ((tz-month-week-day? date)
       (make (tz-month-week-day->date year date)))
      (else
       (assertion-violation 'tzstring-transition
                            "internal error: invalid date"
                            year change date)))))

;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Searching for a DST transition giving the automatically generated
;;; transitions.
;;;
;;; This is complicated because we really need to find *two* entries,
;;; in order to resolve timezone folds. (If a nation really wanted to
;;; troll me, set up your national timezones to have a fold value
;;; greater than one.) We cannot binary search because the search space
;;; is infinite.
;;;
;;; Further, the order of the DST→STD and STD→DST transitions are
;;; different depending if one is in the Northern Hemisphere (US, EU)
;;; or the Southern Hemisphere (Chile, AU).
;;;
;;; All of this complexity is handled using a “DST cursor” object. This
;;; allows us to traverse the infinite list of timezone transitions
;;; while abstracting over which transition actually occurs.
;;;
;;; The DST cursor contains the current year, if it is the first or second
;;; transition in the year, and if the rules are for the Northern or
;;; Southern Hemisphere. Note that TZ strings cannot cope with multiple
;;; DST transitions in the same year (Western Sahara). The North/South
;;; rules are calculated by the ordering of the transitions in the TZ
;;; string and are not calculated from the actual geographic location of
;;; the timezone.

(define-record-type <dst-cursor>
  (%dst-cursor tzrule year transition northern?)
  dst-cursor?
  (tzrule dst-cursor-tzrule)
  (year dst-cursor-year)
  (transition dst-cursor-transition)
  (northern? dst-transition-northern?))

(define-checked (dst-cursor (tzrule tzrule?)
                            (year exact-integer?)
                            (transition
                             (lambda (x)
                               (and (exact-integer? x)
                                    (<= 0 x 1))))
                            (northern? boolean?))
  (%dst-cursor tzrule year transition northern?))

(define (dst->std-transition cursor)
  (tzstring-transition (dst-cursor-year cursor)
                       (tzrule-std-transition
                        (dst-cursor-tzrule cursor))
                       (tzrule-dst-offset
                        (dst-cursor-tzrule cursor))))

(define (std->dst-transition cursor)
  (tzstring-transition (dst-cursor-year cursor)
                       (tzrule-dst-transition
                        (dst-cursor-tzrule cursor))
                       (tzrule-std-offset
                        (dst-cursor-tzrule cursor))))

(define (transitions-to-dst? cursor)
  (let ((northern? (dst-transition-northern? cursor))
        (transition (dst-cursor-transition cursor)))
    (or (and northern? (= transition 1))
        (and (not northern?) (= transition 0)))))

(define (first-transition cursor)
  (if (dst-transition-northern? cursor)
      (std->dst-transition cursor)
      (dst->std-transition cursor)))

(define (second-transition cursor)
  (if (dst-transition-northern? cursor)
      (dst->std-transition cursor)
      (std->dst-transition cursor)))

(define (transition-here cursor)
  (let ((northern? (dst-transition-northern? cursor))
        (transition (dst-cursor-transition cursor)))
    (case northern?
      ((#t)
       (case transition
         ((0) (std->dst-transition cursor))
         ((1) (dst->std-transition cursor))))
      ((#f)
       (case transition
         ((1) (std->dst-transition cursor))
         ((0) (dst->std-transition cursor)))))))

(define (next-cursor cursor)
  ;; Create a cursor for the next transition: either the next transition
  ;; of the year, or the first transition of the next year.
  (let ((transition (dst-cursor-transition cursor))
        (year (dst-cursor-year cursor)))
    (dst-cursor (dst-cursor-tzrule cursor)
                (if (= transition 1)
                    (+ year 1)
                    year)
                (if (= transition 1)
                    0
                    1)
                (dst-transition-northern? cursor))))

(define (previous-cursor cursor)
  ;; Create a cursor for the previous transition: either the previous
  ;; transition of the year, or the last transition of the previous year.
  (let ((transition (dst-cursor-transition cursor))
        (year (dst-cursor-year cursor)))
    (dst-cursor (dst-cursor-tzrule cursor)
                (if (= transition 0)
                    (- year 1)
                    year)
                (if (= transition 0)
                    1
                    0)
                (dst-transition-northern? cursor))))

(define (entry-here cursor)
  ;; Get a synthetic TZDB entry object from the current transition.
  (let* ((timestamp-here (transition-here cursor))
         (timestamp-next (transition-here (next-cursor cursor)))
         (moment-here (utc-timestamp->moment timestamp-here))
         (moment-next (utc-timestamp->moment timestamp-next))
         ;; A timezone transition occurs in the local time, which is
         ;; the offset prior to the transition. Hence, we need to
         ;; convert this transition into the local time *after* the
         ;; transition.
         (timestamp-here (moment->utc-timestamp moment-here
                                                (timestamp-timezone
                                                 timestamp-next))))
    (tzdb-entry moment-here moment-next
                timestamp-here timestamp-next
                (utc-offset-timezone-delta
                 (timestamp-timezone timestamp-here))
                (transitions-to-dst? cursor))))

(define (northern-hemisphere-dst-rules? tzrule)
  ;; NOTE: transition and northern? fields of cursor are not used here.
  (let* ((cursor (dst-cursor tzrule 2000 0 #t))
         (dst->std (dst->std-transition cursor))
         (std->dst (std->dst-transition cursor)))
    (moment<?
     (utc-timestamp->moment std->dst)
     (utc-timestamp->moment dst->std))))
