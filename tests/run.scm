;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-FileCopyrightText: 2024-2026 Arvydas Silanskas
;;; SPDX-License-Identifier: MIT

;;; TODO: Test periodic leap seconds code. This will require freezing
;;; a timezone with a set DST transition.

(import (scheme base)
        (scheme file)
        (srfi 285 clock-time)
        (srfi 285 current-time)
        (srfi 285 date)
        (srfi 285 moment)
        (srfi 285 time-delta)
        (srfi 285 timezone)
        (srfi 285 timestamp)
        (srfi 285 tzdb)
        (srfi 27)
        (srfi 64))

(define (write-delta delta)
  (write (list
          (time-delta-years delta)
          (time-delta-months delta)
          (time-delta-weeks delta)
          (time-delta-days delta)
          (time-delta-hours delta)
          (time-delta-minutes delta)
          (time-delta-seconds delta)
          (time-delta-nanoseconds delta))))

;; test helpers
(define (timestamp-equal? t1 t2)
    (and (date=? (timestamp-date t1) (timestamp-date t2))
         (= (timestamp-hour t1) (timestamp-hour t2))
         (= (timestamp-minute t1) (timestamp-minute t2))
         (= (timestamp-second t1) (timestamp-second t2))
         #;(eq? (timestamp-timezone t1) (timestamp-timezone t2))))

(define (dt-equal? dt1 dt2)
    (and (= (time-delta-years dt1) (time-delta-years dt2))
         (= (time-delta-months dt1) (time-delta-months dt2))
         (= (time-delta-weeks dt1) (time-delta-weeks dt2))
         (= (time-delta-days dt1) (time-delta-days dt2))
         (= (time-delta-hours dt1) (time-delta-hours dt2))
         (= (time-delta-minutes dt1) (time-delta-minutes dt2))
         (= (time-delta-seconds dt1) (time-delta-seconds dt2))
         (= (time-delta-nanoseconds dt1) (time-delta-nanoseconds dt2))))

(test-begin "Date-Time")

;;; dates

(test-group "Date constructor, getters"
    (test-assert (date? (make-date 2020 1 1)))
    (test-assert (date? (make-date 2020 2 29)))
    (test-assert (date? (make-date 2000 2 29)))
    (test-error (make-date 2020 1 32))
    (test-error (make-date 2020 1 -1))
    (test-error (make-date 2020 0 1))
    (test-error (make-date 2020 13 1))
    (test-error (make-date 2020.1 1 1))
    (test-error (make-date 2020 1.1 1))
    (test-error (make-date 2020 1 1.1))
    (test-error (make-date 1900 2 29))
    (test-equal 2000 (date-year (make-date 2000 1 2)))
    (test-equal 1 (date-month (make-date 2000 1 2)))
    (test-equal 2 (date-day (make-date 2000 1 2)))
    (let-values (((y m d) (date-ymd (make-date 2000 1 2))))
      (test-equal 2000 y)
      (test-equal 1 m)
      (test-equal 2 d)))

(test-group "Date->ISO-8601"
    (test-equal "2020-01-01" (date->iso-8601 (make-date 2020 1 1)))
    (test-equal "2020-11-12" (date->iso-8601 (make-date 2020 11 12)))
    (test-equal "0000-01-01" (date->iso-8601 (make-date 0 1 1)))
    (test-equal "-0001-01-01" (date->iso-8601 (make-date -1 1 1)))
    (test-equal "99999-01-01" (date->iso-8601 (make-date 99999 1 1))))

(test-group "Week & weekday calculation"
  (test-equal 7 (date-iso-weekday (make-date 2025 10 12)))
  (test-equal 1 (date-iso-weekday (make-date 2025 10 13)))
  (test-equal 42 (date-iso-week (make-date 2025 10 14)))
  (test-equal 2025 (date-iso-week-year (make-date 2025 10 14)))
  (test-assert (date=? (make-iso-week-date 2025 42 2)
                       (make-date 2025 10 14)))
  (test-equal 52 (weeks-in-iso-year 2025))

  (test-equal 1 (date-iso-week (make-date 2008 12 29)))
  (test-equal 2009 (date-iso-week-year (make-date 2008 12 29)))
  (test-assert (date=? (make-iso-week-date 2009 01 01)
                       (make-date 2008 12 29)))

  (test-equal 53 (weeks-in-iso-year 2009))
  (test-equal 53 (date-iso-week (make-date 2010 1 2)))
  (test-equal 2009 (date-iso-week-year (make-date 2010 1 2)))
  (test-assert (date=? (make-iso-week-date 2009 53 6)
                       (make-date 2010 1 2)))

  ;; years where January 1 falls on a Friday: ISO week 1 starts on Jan 4
  (test-group "Week starts on January 4th"
    (test-equal 53 (date-iso-week (make-date 2016 1 1)))
    (test-equal 2015 (date-iso-week-year (make-date 2016 1 1)))
    (test-assert (date=? (make-iso-week-date 2015 53 5)
                         (make-date 2016 1 1)))
  
    (test-equal 1 (date-iso-week (make-date 2016 1 4)))
    (test-assert (date=? (make-iso-week-date 2016 01 01)
                         (make-date 2016 01 04)))
  
    (test-equal 1 (date-iso-week (make-date 2016 1 10)))
    (test-assert (date=? (make-iso-week-date 2016 01 7)
                         (make-date 2016 1 10)))
  
    (test-equal 22 (date-iso-week (make-date 2016 6 1)))
    (test-assert (date=? (make-iso-week-date 2016 22 3)
                         (make-date 2016 06 01)))

    (test-equal 52 (date-iso-week (make-date 2016 12 31)))
    (test-assert (date=? (make-iso-week-date 2016 52 6)
                         (make-date 2016 12 31))))

  ;; years where January 1 falls on a Saturday: ISO week 1 starts on Jan 3
  (test-group "Week starts on January 3rd"
    (test-equal 52 (date-iso-week (make-date 2022 1 1)))
    (test-equal 2021 (date-iso-week-year (make-date 2022 1 1)))
    (test-assert (date=? (make-iso-week-date 2021 52 6)
                         (make-date 2022 01 01)))
  
    (test-equal 52 (date-iso-week (make-date 2022 1 2)))
    (test-assert (date=? (make-iso-week-date 2021 52 7)
                         (make-date 2022 01 02)))
  
    (test-equal 1 (date-iso-week (make-date 2022 1 3)))
    (test-assert (date=? (make-iso-week-date 2022 01 1)
                         (make-date 2022 01 03)))
  
    (test-equal 1 (date-iso-week (make-date 2022 1 9)))
    (test-assert (date=? (make-iso-week-date 2022 01 07)
                         (make-date 2022 01 09)))

    (test-equal 2 (date-iso-week (make-date 2022 1 10)))
    (test-assert (date=? (make-iso-week-date 2022 02 01)
                         (make-date 2022 01 10)))
  
    (test-equal 52 (date-iso-week (make-date 2022 12 31)))
    (test-assert (date=? (make-iso-week-date 2022 52 6)
                         (make-date 2022 12 31))))

  ;; years where January 1 falls on a Sunday: ISO week 1 starts on Jan 2
  (test-group "Week starts on January 2nd"
    (test-equal 52 (date-iso-week (make-date 2023 1 1)))
    (test-equal 2022 (date-iso-week-year (make-date 2023 1 1)))
    (test-assert (date=? (make-iso-week-date 2022 52 7)
                         (make-date 2023 01 01)))
  
    (test-equal 1 (date-iso-week (make-date 2023 1 2)))
    (test-assert (date=? (make-iso-week-date 2023 01 01)
                         (make-date 2023 01 02)))
  
    (test-equal 1 (date-iso-week (make-date 2023 1 8)))
    (test-assert (date=? (make-iso-week-date 2023 01 07)
                         (make-date 2023 01 08)))
  
    (test-equal 52 (date-iso-week (make-date 2023 12 31)))
    (test-assert (date=? (make-iso-week-date 2023 52 07)
                         (make-date 2023 12 31))))

  ;; early-January dates belonging to the last week of the previous year
  (test-group "Early January"
    (test-equal 53 (date-iso-week (make-date 1993 1 3)))
    (test-equal 1992 (date-iso-week-year (make-date 1993 1 3)))
    (test-assert (date=? (make-iso-week-date 1992 53 07)
                         (make-date 1993 01 03)))
  
    (test-equal 52 (date-iso-week (make-date 1994 1 1)))
    (test-equal 1993 (date-iso-week-year (make-date 1994 1 1)))
    (test-assert (date=? (make-iso-week-date 1992 53 07)
                         (make-date 1993 01 03)))
  
    (test-equal 52 (date-iso-week (make-date 2017 1 1)))
    (test-equal 2016 (date-iso-week-year (make-date 2017 1 1)))
    (test-assert (date=? (make-iso-week-date 2016 52 7)
                         (make-date 2017 01 01))))

  ;; late-December dates belonging to week 1 of the next year
  (test-group "Late December"
    (test-equal 1 (date-iso-week (make-date 2024 12 30)))
    (test-equal 2025 (date-iso-week-year (make-date 2024 12 30)))
    (test-assert (date=? (make-iso-week-date 2025 01 01)
                         (make-date 2024 12 30))))
)

(test-group "Rata Die"
    (test-equal 1 (date->rata-die (make-date 1 1 1)))
    (test-equal 739539 (date->rata-die (make-date 2025 10 15)))
    (test-equal -1 (date->rata-die (make-date 0 12 30)))
    (test-equal -365 (date->rata-die (make-date 0 1 1)))
    (test-equal -366 (date->rata-die (make-date -1 12 31)))

    (test-assert (date=? (make-date 1 1 1) (rata-die->date 1)))
    (test-assert (date=? (make-date 2025 10 15) (rata-die->date 739539)))
    (test-assert (date=? (make-date 0 12 30) (rata-die->date -1)))
    (test-assert (date=? (make-date 0 1 1) (rata-die->date -365)))
    (test-assert (date=? (make-date -1 12 31) (rata-die->date -366))))

(test-group "MJD"
    (test-equal 0 (date->mjd (make-date 1858 11 17)))
    (test-equal 60965 (date->mjd (make-date 2025 10 17)))

    (test-assert (date=? (make-date 1858 11 17) (mjd->date 0)))
    (test-assert (date=? (make-date 2025 10 17) (mjd->date 60965))))

(test-group "Date comparators"
    (test-assert (not (date=? (make-date 2021 1 1) (make-date 2020 1 1))))
    (test-assert (not (date=? (make-date 2020 2 1) (make-date 2020 1 1))))
    (test-assert (not (date=? (make-date 2020 1 2) (make-date 2020 1 1))))
    (test-assert (date=? (make-date 2020 1 1) (make-date 2020 1 1)))

    (test-assert (date<? (make-date 2020 2 2) (make-date 2021 1 1)))
    (test-assert (date<? (make-date 2020 2 2) (make-date 2020 3 1)))
    (test-assert (date<? (make-date 2020 2 2) (make-date 2020 2 3)))
    (test-assert (not (date<? (make-date 2020 2 2) (make-date 2020 2 2))))
    (test-assert (not (date<? (make-date 2021 1 1) (make-date 2020 2 2))))
    (test-assert (not (date<? (make-date 2020 3 1) (make-date 2020 2 2))))
    (test-assert (not (date<? (make-date 2020 2 3) (make-date 2020 2 2))))

    (test-assert (date<=? (make-date 2020 2 2) (make-date 2021 1 1)))
    (test-assert (date<=? (make-date 2020 2 2) (make-date 2020 3 1)))
    (test-assert (date<=? (make-date 2020 2 2) (make-date 2020 2 3)))
    (test-assert (date<=? (make-date 2020 2 2) (make-date 2020 2 2)))
    (test-assert (not (date<=? (make-date 2021 1 1) (make-date 2020 2 2))))
    (test-assert (not (date<=? (make-date 2020 3 1) (make-date 2020 2 2))))
    (test-assert (not (date<=? (make-date 2020 2 3) (make-date 2020 2 2))))

    (test-assert (date>? (make-date 2021 1 1) (make-date 2020 2 2)))
    (test-assert (date>? (make-date 2020 3 1) (make-date 2020 2 2)))
    (test-assert (date>? (make-date 2020 2 3) (make-date 2020 2 2)))
    (test-assert (not (date>? (make-date 2020 2 2) (make-date 2020 2 2))))
    (test-assert (not (date>? (make-date 2020 2 2) (make-date 2021 1 1))))
    (test-assert (not (date>? (make-date 2020 2 2) (make-date 2020 3 1))))
    (test-assert (not (date>? (make-date 2020 2 2) (make-date 2020 2 3))))

    (test-assert (date>=? (make-date 2021 1 1) (make-date 2020 2 2)))
    (test-assert (date>=? (make-date 2020 3 1) (make-date 2020 2 2)))
    (test-assert (date>=? (make-date 2020 2 3) (make-date 2020 2 2)))
    (test-assert (date>=? (make-date 2020 2 2) (make-date 2020 2 2)))
    (test-assert (not (date>=? (make-date 2020 2 2) (make-date 2021 1 1))))
    (test-assert (not (date>=? (make-date 2020 2 2) (make-date 2020 3 1))))
    (test-assert (not (date>=? (make-date 2020 2 2) (make-date 2020 2 3)))))

(test-group "Thanksgiving test"
  (let ((american-thanksgiving
         (lambda (year) (nth-in-month year 11 4 4))))
    (test-equal 27 (american-thanksgiving 2025))
    (test-equal 26 (american-thanksgiving 2026))
    (test-equal 25 (american-thanksgiving 2027))
    (test-equal 23 (american-thanksgiving 2028))))

(test-group "days in month"
  (test-equal 31 (days-in-month 2026 1))
  (test-equal 28 (days-in-month 2026 2))
  (test-equal 29 (days-in-month 2024 2))
  (test-equal 31 (days-in-month 2024 3))
  (test-equal 30 (days-in-month 2024 4))
  (test-equal 31 (days-in-month 2024 5))
  (test-equal 30 (days-in-month 2024 6))
  (test-equal 31 (days-in-month 2024 7))
  (test-equal 31 (days-in-month 2024 8))
  (test-equal 30 (days-in-month 2024 9))
  (test-equal 31 (days-in-month 2024 10))
  (test-equal 30 (days-in-month 2024 11))
  (test-equal 31 (days-in-month 2024 12)))

;; clock-time

(test-group "Clock time"
    (test-assert (clock-time? (make-clock-time 23 0 11)))
    (test-assert (clock-time? (make-clock-time 23 0 11 #e1e8)))
    (test-error (make-clock-time 24 1 1))
    (test-error (make-clock-time -1 1 1))
    (test-error (make-clock-time 23 100 1))
    (test-error (make-clock-time 23 -1 1))
    (test-error (make-clock-time 23 1 -1))
    (test-error (make-clock-time 23 1 1+1i))

    (test-equal 23 (clock-time-hour (make-clock-time 23 1 2 100)))
    (test-equal 1 (clock-time-minute (make-clock-time 23 1 2 100)))
    (test-equal 2 (clock-time-second (make-clock-time 23 1 2 100)))
    (test-equal 100 (clock-time-nanosecond (make-clock-time 23 1 2 100)))

    (let-values (((h m s ns) (clock-time-values (make-clock-time 23 1 2 100))))
      (test-equal 23 h)
      (test-equal 1 m)
      (test-equal 2 s)
      (test-equal 100 ns)))

(test-group "Moment comparators"
  (define (make-moment date second)
    (let*-values (((minute second) (floor/ second 60))
                  ((hour minute) (floor/ minute 60)))
      (timestamp->moment (date+clock-time->timestamp
                          date
                          (make-clock-time hour minute second)
                          utc-timezone))))
    (test-assert "not moment=? 1" (not (moment=? (make-moment (make-date 2024 1 1) 1) (make-moment (make-date 2025 1 1) 1))))
    (test-assert "not moment=? 2" (not (moment=? (make-moment (make-date 2025 1 1) 2) (make-moment (make-date 2025 1 1) 1))))
    (test-assert "moment=?" (moment=? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 1)))

    (test-assert "moment<? 1" (moment<? (make-moment (make-date 2024 1 1) 2) (make-moment (make-date 2025 1 1) 1)))
    (test-assert "moment<? 2" (moment<? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 2)))
    (test-assert "not moment<? 1"(not (moment<? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 1))))
    (test-assert "not moment<? 2" (not (moment<? (make-moment (make-date 2026 1 1) 1) (make-moment (make-date 2025 1 1) 1))))
    (test-assert "not moment<? 3" (not (moment<? (make-moment (make-date 2025 1 1) 2) (make-moment (make-date 2025 1 1) 1))))

    (test-assert "moment<=? 1" (moment<=? (make-moment (make-date 2024 1 1) 2) (make-moment (make-date 2025 1 1) 1)))
    (test-assert "moment<=? 2" (moment<=? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 2)))
    (test-assert "moment<=? 3" (moment<=? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 1)))
    (test-assert "not moment<=? 1" (not (moment<=? (make-moment (make-date 2026 1 1) 1) (make-moment (make-date 2025 1 1) 1))))
    (test-assert "not moment<=? 2" (not (moment<=? (make-moment (make-date 2025 1 1) 2) (make-moment (make-date 2025 1 1) 1))))

    (test-assert "moment>? 1" (moment>? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2024 1 1) 2)))
    (test-assert "moment>? 2" (moment>? (make-moment (make-date 2025 1 1) 2) (make-moment (make-date 2025 1 1) 1)))
    (test-assert "not moment>? 1" (not (moment>? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 1))))
    (test-assert "not moment>? 2" (not (moment>? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2026 1 1) 1))))
    (test-assert "not moment>? 3" (not (moment>? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 2))))

    (test-assert "moment>=? 1" (moment>=? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2024 1 1) 2)))
    (test-assert "moment>=? 2" (moment>=? (make-moment (make-date 2025 1 1) 2) (make-moment (make-date 2025 1 1) 1)))
    (test-assert "moment>=? 3" (moment>=? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 1)))
    (test-assert "not moment>=? 1" (not (moment>=? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2026 1 1) 1))))
    (test-assert "not moment>=? 2" (not (moment>=? (make-moment (make-date 2025 1 1) 1) (make-moment (make-date 2025 1 1) 2)))))

(test-group "moment add only seconds"
  (let* ((moment (timestamp->moment (date+clock-time->timestamp
                                     (make-date 2026 01 01)
                                     (make-clock-time 12 00 00)
                                     utc-timezone)))
         (moment (moment-add-seconds moment 60))
         (timestamp (moment->timestamp moment utc-timezone)))
    (test-equal 2026 (timestamp-year timestamp))
    (test-equal 01 (timestamp-month timestamp))
    (test-equal 01 (timestamp-day timestamp))
    (test-equal 12 (timestamp-hour timestamp))
    (test-equal 01 (timestamp-minute timestamp))
    (test-equal 00 (timestamp-second timestamp))
    (test-equal 0 (timestamp-nanosecond timestamp))))

(test-group "moment add seconds and nanoseconds"
  (let* ((moment (timestamp->moment (date+clock-time->timestamp
                                     (make-date 2026 01 01)
                                     (make-clock-time 12 00 00)
                                     utc-timezone)))
         (moment (moment-add-seconds moment 60 1000))
         (timestamp (moment->timestamp moment utc-timezone)))
    (test-equal 2026 (timestamp-year timestamp))
    (test-equal 01 (timestamp-month timestamp))
    (test-equal 01 (timestamp-day timestamp))
    (test-equal 12 (timestamp-hour timestamp))
    (test-equal 01 (timestamp-minute timestamp))
    (test-equal 00 (timestamp-second timestamp))
    (test-equal 1000 (timestamp-nanosecond timestamp))))

(test-group "moment subtract only seconds"
  (let* ((moment (timestamp->moment (date+clock-time->timestamp
                                     (make-date 2026 01 01)
                                     (make-clock-time 12 00 00)
                                     utc-timezone)))
         (moment (moment-add-seconds moment -30))
         (timestamp (moment->timestamp moment utc-timezone)))
    (test-equal 2026 (timestamp-year timestamp))
    (test-equal 01 (timestamp-month timestamp))
    (test-equal 01 (timestamp-day timestamp))
    (test-equal 11 (timestamp-hour timestamp))
    (test-equal 59 (timestamp-minute timestamp))
    (test-equal 30 (timestamp-second timestamp))
    (test-equal 0 (timestamp-nanosecond timestamp))))

(test-group "moment subtract seconds and nanoseconds"
  (let* ((moment (timestamp->moment (date+clock-time->timestamp
                                     (make-date 2026 01 01)
                                     (make-clock-time 12 00 00)
                                     utc-timezone)))
         (moment (moment-add-seconds moment -30 -1))
         (timestamp (moment->timestamp moment utc-timezone)))
    (test-equal 2026 (timestamp-year timestamp))
    (test-equal 01 (timestamp-month timestamp))
    (test-equal 01 (timestamp-day timestamp))
    (test-equal 11 (timestamp-hour timestamp))
    (test-equal 59 (timestamp-minute timestamp))
    (test-equal 29 (timestamp-second timestamp))
    (test-equal 999999999 (timestamp-nanosecond timestamp))))

(test-group "moment add seconds and subtract nanoseconds"
  (let* ((moment (timestamp->moment (date+clock-time->timestamp
                                     (make-date 2026 01 01)
                                     (make-clock-time 12 00 00)
                                     utc-timezone)))
         (moment (moment-add-seconds moment 60 -1))
         (timestamp (moment->timestamp moment utc-timezone)))
    (test-equal 2026 (timestamp-year timestamp))
    (test-equal 01 (timestamp-month timestamp))
    (test-equal 01 (timestamp-day timestamp))
    (test-equal 12 (timestamp-hour timestamp))
    (test-equal 00 (timestamp-minute timestamp))
    (test-equal 59 (timestamp-second timestamp))
    (test-equal 999999999 (timestamp-nanosecond timestamp))))

(test-group "moment subtract seconds and add nanoseconds"
  (let* ((moment (timestamp->moment (date+clock-time->timestamp
                                     (make-date 2026 01 01)
                                     (make-clock-time 12 00 00)
                                     utc-timezone)))
         (moment (moment-add-seconds moment -30 #e1e9))
         (timestamp (moment->timestamp moment utc-timezone)))
    (test-equal 2026 (timestamp-year timestamp))
    (test-equal 01 (timestamp-month timestamp))
    (test-equal 01 (timestamp-day timestamp))
    (test-equal 11 (timestamp-hour timestamp))
    (test-equal 59 (timestamp-minute timestamp))
    (test-equal 31 (timestamp-second timestamp))
    (test-equal 0 (timestamp-nanosecond timestamp))))

(test-group "Moment difference"
  (let-syntax ((test-for-seconds
                (syntax-rules ()
                  ((_ delta seconds nanoseconds)
                   (begin
                     (test-equal 0 (time-delta-years delta))
                     (test-equal 0 (time-delta-months delta))
                     (test-equal 0 (time-delta-weeks delta))
                     (test-equal 0 (time-delta-days delta))
                     (test-equal 0 (time-delta-hours delta))
                     (test-equal 0 (time-delta-minutes delta))
                     (test-equal seconds (time-delta-seconds delta))
                     (test-equal nanoseconds (time-delta-nanoseconds delta)))))))
    (test-group "Moment difference, same moment"
      (let* ((m (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00)))
             (delta (moment-difference m m)))
        (test-for-seconds delta 0 0)))
    (test-group "Moment difference, one second apart"
      (let* ((ts (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00)))
             (ts2 (timestamp->moment (make-timestamp utc-timezone
                                                     2026 01 01
                                                     12 00 01)))
             (delta (moment-difference ts2 ts)))
        (test-for-seconds delta 1 0)))
    (test-group "Moment difference, one minute apart"
      (let* ((ts (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00)))
             (ts2 (timestamp->moment (make-timestamp utc-timezone
                                                     2026 01 01
                                                     12 01 00)))
             (delta (moment-difference ts2 ts)))
        (test-for-seconds delta 60 0)))
    (test-group "Moment difference, one hour apart"
      (let* ((ts (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00)))
             (ts2 (timestamp->moment (make-timestamp utc-timezone
                                                     2026 01 01
                                                     13 00 00)))
             (delta (moment-difference ts2 ts)))
        (test-for-seconds delta 3600 0)))
    (test-group "Moment difference, one day apart"
      (let* ((ts (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00)))
             (ts2 (timestamp->moment (make-timestamp utc-timezone
                                                     2026 01 02
                                                     12 00 00)))
             (delta (moment-difference ts2 ts)))
        (test-for-seconds delta 86400 0)))
    (test-group "Moment difference, one day apart, negative"
      (let* ((ts (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00)))
             (ts2 (timestamp->moment (make-timestamp utc-timezone
                                                     2026 01 02
                                                     12 00 00)))
             (delta (moment-difference ts ts2)))
        (test-for-seconds delta -86400 0)))
    (test-group "Moment difference, one nanosecond apart"
      (let* ((ts (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00 0)))
             (ts2 (timestamp->moment (make-timestamp utc-timezone
                                                     2026 01 01
                                                     12 00 00 1)))
             (delta (moment-difference ts2 ts)))
        (test-for-seconds delta 0 1)))
    (test-group "Moment difference, one nanosecond apart, negative"
      (let* ((ts (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00 0)))
             (ts2 (timestamp->moment (make-timestamp utc-timezone
                                                     2026 01 01
                                                     12 00 00 1)))
             (delta (moment-difference ts ts2)))
        (test-for-seconds delta 0 -1)))
    (test-group "Moment difference, negative 1.5 seconds"
      (let* ((ts (timestamp->moment (make-timestamp utc-timezone
                                                    2026 01 01
                                                    12 00 00 0)))
             (ts2 (timestamp->moment (make-timestamp utc-timezone
                                                     2026 01 01
                                                     12 00 01 #e5e8)))
             (delta (moment-difference ts ts2)))
        (test-for-seconds delta -1 #e-5e8)))
))

(test-group "Timestamp constructors, getters"
    (test-assert (timestamp? (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 0 0)))
    (test-assert (timestamp? (make-timestamp (tz-timezone "Europe/Vilnius")2020 1 1 10 0 0 0 0)))
    (test-assert (timestamp? (date+clock-time->timestamp (make-date 2020 1 1) (make-clock-time 10 0 0) (tz-timezone "Europe/Vilnius"))))
    (test-assert (timestamp? (date+clock-time->timestamp (make-date 2020 1 1) (make-clock-time 10 0 0) (tz-timezone "Europe/Vilnius") 0)))

    ;; Invalid fold
    (test-assert
     "Invalid fold"
     (guard (x (else (and (invalid-timestamp-error? x)
                          (timestamp? (condition-invalid-timestamp x))
                          (not (valid-timestamp? (condition-invalid-timestamp x)))
                          (invalid-fold-error? x))))
       (make-timestamp (tz-timezone "Europe/Vilnius")
                       2020 1 1
                       10 0 0 0 1)
       #f))
    ;; clock is moved forward at 3:00, such time doesn't exist
    (test-assert
     "Ambiguous offset"
     (guard (x (else (and (invalid-timestamp-error? x)
                          (timestamp? (condition-invalid-timestamp x))
                          (not (valid-timestamp? (condition-invalid-timestamp x)))
                          (ambiguous-offset-error? x)
                          (time-delta?
                           (ambiguous-offset-error:previous-offset x))
                          (time-delta?
                           (ambiguous-offset-error:next-offset x)))))
       (make-timestamp (tz-timezone "Europe/Vilnius") 2025 3 30 3 30 0 0)
       #f))
    ;; clock is moved backwards at 4:00, this time happens twice, check if fold = 1 works
    (test-assert (timestamp? (make-timestamp (tz-timezone "Europe/Vilnius") 2025 10 26 3 30 0  0 0)))
    (test-assert (timestamp? (make-timestamp (tz-timezone "Europe/Vilnius") 2025 10 26 3 30 0 0 1)))

    (test-assert (date=? (make-date 2020 1 1) (timestamp-date (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 0 0))))
    (test-equal 2020 (timestamp-year (make-timestamp (tz-timezone "Europe/Vilnius")2020 1 1 10 0 0 )))
    (test-equal 1 (timestamp-month (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 2 10 0 0 )))
    (test-equal 2 (timestamp-day (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 2 10 0 0 )))
    (let-values (((y m d) (timestamp-ymd (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 2 10 0 0 ))))
        (test-equal 2020 y)
        (test-equal 1 m)
        (test-equal 2 d))

    (test-equal 10 (clock-time-hour (timestamp-clock-time (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 1 2 ))))
    (test-equal 1 (clock-time-minute (timestamp-clock-time (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 1 2 ))))
    (test-equal 2 (clock-time-second (timestamp-clock-time (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 1 2 ))))
    (test-equal 10 (timestamp-hour (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 1 2 )))
    (test-equal 1 (timestamp-minute (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 1 2 )))
    (test-equal 2 (timestamp-second (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 1 2 )))
    (let-values (((h m s ns) (timestamp-clock-values (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 1 2 ))))
        (test-equal 10 h)
        (test-equal 1 m)
        (test-equal 2 s)
        (test-equal 0 ns))

    (test-equal (tz-timezone "Europe/Vilnius") (timestamp-timezone (make-timestamp (tz-timezone "Europe/Vilnius") 2020 1 1 10 1 2 )))
    (test-equal 0 (timestamp-fold (make-timestamp (tz-timezone "Europe/Vilnius") 2025 10 26 3 30 0 0)))
    (test-equal 1 (timestamp-fold (make-timestamp (tz-timezone "Europe/Vilnius") 2025 10 26 3 30 0 0 1))))

(test-group "Moment to/from timestamp conversion, TZDB timezone"
    ;; non-leap case
    (let ((timestamp (make-timestamp  (tz-timezone "Europe/Vilnius") 2026 2 3 3 2 3))
          (utc-timestamp (make-timestamp utc-timezone 2026 02 03 1 2 3)))
      (let ((moment (timestamp->moment timestamp))
            (moment-utc (timestamp->moment utc-timestamp)))
        (test-assert "UTC moment and TZDB moment are equal"
                     (moment=? moment moment-utc))
        (test-assert "Converting back UTC moment returns same timestamp"
                     (timestamp-equal? utc-timestamp (moment->timestamp moment utc-timezone)))
        (test-assert "Converting back TZDB moment returns same timestamp"
                     (timestamp-equal? timestamp (moment->timestamp moment (tz-timezone "Europe/Vilnius")))))))

(test-group "Timezone names"
  (test-equal "Etc/UTC" (timezone-tzdb-name utc-timezone))
  (test-assert "Europe/Vilnius" (timezone-tzdb-name (tz-timezone "Europe/Vilnius")))
  (test-equal "Etc/GMT+5" (timezone-tzdb-name (utc-offset-timezone (hours-delta -5))))
  (test-equal "Etc/GMT-5" (timezone-tzdb-name (utc-offset-timezone (hours-delta 5)))))

(test-group "Timestamp to/from posix"
    (let ((t1 (make-timestamp utc-timezone 2015 6 30 23 59 59 ))
          (t3 (make-timestamp (tz-timezone "Europe/Vilnius") 2015 7 1 2 59 59 ))
          (posix 1435708799)
          (project (lambda (x)
                     (let-values (((x y) (timestamp->utc-posix-time x)))
                       x))))
      (test-equal "utc timestamp" posix (project t1))
      (test-equal "posix timestamp" posix (project t3))
      (test-assert "utc and posix" (timestamp-equal? t1 (posix-time->utc-timestamp posix)))))

(test-group "Timestamp timezone conversion"
    (let ((t1 (make-timestamp (tz-timezone "Europe/Vilnius") 2026 2 3 5 0 0  ))
          (t2 (make-timestamp (tz-timezone "America/New_York") 2026 2 2 22 0 0 )))
      (test-assert (timestamp-equal? t1 (timestamp-in-timezone t2 (tz-timezone "Europe/Vilnius"))))
      (test-assert (timestamp-equal? t2 (timestamp-in-timezone t1 (tz-timezone "America/New_York"))))))

(test-group "Timestamp timezone offset"
    (let ((t1 (make-timestamp (tz-timezone "Europe/Vilnius") 2026 2 3 5 0 0 ))
          (dt1 (hours-delta 2))
          (t2 (make-timestamp (tz-timezone "America/New_York") 2026 2 2 22 0 0 ))
          (dt2 (hours-delta -5)))
      (test-assert (dt-equal? dt1 (timestamp-timezone-offset t1)))
      (test-assert (dt-equal? dt2 (timestamp-timezone-offset t2)))))

(test-group "Timestamp dst?"
  (let ((dst (make-timestamp  (tz-timezone "America/New_York") 2026 03 08 12 0 0 ))
        (std (make-timestamp  (tz-timezone "America/New_York") 2026 03 08 1 0 0 )))
    (test-assert "dst?" (timestamp-timezone-dst? dst))
    (test-assert "not dst?" (not (timestamp-timezone-dst? std)))))

(test-group "Timestamp->ISO-8601"
    (test-equal "2026-01-02T03:04:05+02:00" (timestamp->iso-8601 (make-timestamp  (tz-timezone "Europe/Vilnius") 2026 1 2 3 4 5 )))
    (test-equal "2026-01-02T03:04:05-05:00" (timestamp->iso-8601 (make-timestamp  (tz-timezone "America/New_York") 2026 1 2 3 4 5 )))
    (test-equal "2026-01-02T03:04:05Z" (timestamp->iso-8601 (make-timestamp utc-timezone 2026 1 2 3 4 5 )))
    (test-equal "2026-01-02T03:04:05+02:30" (timestamp->iso-8601 (make-timestamp  (utc-offset-timezone (time-delta+ (hours-delta 2) (minutes-delta 30))) 2026 1 2 3 4 5 )))
    (test-equal "2026-01-02T03:04:05.1Z" (timestamp->iso-8601 (make-timestamp utc-timezone 2026 1 2 3 4 5 #e1e8 )))
    (test-equal "2026-01-02T03:04:05.333333333Z" (timestamp->iso-8601 (make-timestamp utc-timezone 2026 1 2 3 4 5 (/ #e1e9 3)))))

;; timezone

(test-group "Timezones"
    (test-assert (timezone? utc-timezone))
    (test-assert (timezone? (utc-offset-timezone (hours-delta 1))))
    (test-assert (timezone? (system-timezone)))
    (test-assert (list? (tz-timezones)))
    (for-each (lambda (timezone-name)
                (test-assert timezone-name
                             (timezone? (tz-timezone timezone-name))))
              (tz-timezones)))

;; dt

(test-group "dt"
  (let* ((time-delta (time-delta+ (years-delta 1)
                                  (years-delta 10)
                                  (months-delta 2)
                                  (months-delta 10)
                                  (weeks-delta 3)
                                  (weeks-delta 10)
                                  (days-delta 4)
                                  (days-delta 10)
                                  (hours-delta 5)
                                  (hours-delta 10)
                                  (minutes-delta 6)
                                  (minutes-delta 10)
                                  (seconds-delta 7)
                                  (seconds-delta 10)))
         (time-delta* (time-delta- time-delta)))
    (test-assert (time-delta? time-delta))
    (test-equal 11 (time-delta-years time-delta))
    (test-equal 12 (time-delta-months time-delta))
    (test-equal 13 (time-delta-weeks time-delta))
    (test-equal 14 (time-delta-days time-delta))
    (test-equal 15 (time-delta-hours time-delta))
    (test-equal 16 (time-delta-minutes time-delta))
    (test-equal 17 (time-delta-seconds time-delta))
    (test-equal -11 (time-delta-years time-delta*))
    (test-equal -12 (time-delta-months time-delta*))
    (test-equal -13 (time-delta-weeks time-delta*))
    (test-equal -14 (time-delta-days time-delta*))
    (test-equal -15 (time-delta-hours time-delta*))
    (test-equal -16 (time-delta-minutes time-delta*))
    (test-equal -17 (time-delta-seconds time-delta*))))

(test-group "normalize-time-components-to-seconds"
  (let-syntax ((n
                (syntax-rules ()
                  ((_ hours-in minutes-in seconds-in nanoseconds-in
                      seconds-out nanoseconds-out)
                   (let* ((time-delta
                           (time-delta+
                            (hours-delta hours-in)
                            (minutes-delta minutes-in)
                            (seconds-delta seconds-in)
                            (nanoseconds-delta nanoseconds-in)))
                          (normalized
                           (normalize-time-components-to-seconds
                            time-delta)))
                     (test-equal (list seconds-out nanoseconds-out)
                                 (list (time-delta-seconds normalized)
                                       (time-delta-nanoseconds normalized))))))))
    (n 0 0 0 0 0 0)
    (n 0 0 1 1 1 1)
    (n 0 0 1 -1 0 999999999)
    (n 0 0 -1 -1 -1 -1)
    (n 0 0 -1 1 0 -999999999)
    (n 0 0 0 #e1e9 1 0)
    (n 0 0 0 #e1.5e9 1 #e5e8)
    (n 1 0 0 0 3600 0)
    (n 0 1 0 0 60 0)
    (n -1 0 1800 0 -1800 0)
    (n 1 60 0 0 7200 0)))

(test-group "normalize-time-components-to-hours"
  (let-syntax ((n
                (syntax-rules ()
                  ((_ hours-in minutes-in seconds-in nanoseconds-in
                      hours-out minutes-out seconds-out nanoseconds-out)
                   (let* ((time-delta
                           (time-delta+
                            (hours-delta hours-in)
                            (minutes-delta minutes-in)
                            (seconds-delta seconds-in)
                            (nanoseconds-delta nanoseconds-in)))
                          (normalized
                           (normalize-time-components-to-hours
                            time-delta)))
                     (test-equal (list hours-out
                                       minutes-out
                                       seconds-out
                                       nanoseconds-out)
                                 (list (time-delta-hours normalized)
                                       (time-delta-minutes normalized)
                                       (time-delta-seconds normalized)
                                       (time-delta-nanoseconds normalized))))))))
    (n 0 0 0 0 0 0 0 0)
    (n 1 1 1 1 1 1 1 1)
    (n 0 0 60 0 0 1 0 0)
    (n 0 0 86400 0 24 0 0 0)
    (n 1 -60 1 #e-1e9 0 0 0 0)
    (n -1 0 1 0 0 -59 -59 0)))

;; date arithmetic

(test-group "date+"
    (test-assert (date=? (make-date 2021 12 31) (date+ (make-date 2021 1 1) (time-delta+ (days-delta -1) (years-delta 1)))))
    (test-assert (date=? (make-date -2020 1 1) (date+ (make-date -2021 1 1) (years-delta 1))))
    (test-assert (date=? (make-date 2021 2 28) (date+ (make-date 2021 1 31) (months-delta 1))))
    (test-assert (date=? (make-date 2021 1 8) (date+ (make-date 2021 1 1) (weeks-delta 1))))
    ;; months overflow
    (test-assert (date=? (make-date 2022 2 1) (date+ (make-date 2021 1 1) (months-delta 13))))
    ;; days overflow
    (test-assert (date=? (make-date 2022 2 1) (date+ (make-date 2021 1 1) (days-delta 396))))
    (test-error (date+ (make-date 2021 1 1) (hours-delta 1)))
    (test-error (date+ (make-date 2021 1 1) (minutes-delta 1)))
    (test-error (date+ (make-date 2021 1 1) (seconds-delta 1))))

(define (random-day)
  (let* ((year (if (zero? (random-integer 2))
                              2026
                              2024))
                    (day (if (leap-year? year)
                             (random-integer 367)
                             (random-integer 366))))
               (rata-die->date
                (+ (date->rata-die (make-date year 1 1))
                   day))))

(test-group "date-difference"
  (do ((i 0 (+ i 1)))
      ((= i 100))
    (let* ((day1 (random-day))
           (day2 (random-day))
           (delta (date-difference day1 day2)))
      #;(begin
        (display "day 1: ")
        (display (date->iso-8601 day1))
        (newline)
        (display "day 2: ")
        (display (date->iso-8601 day2))
        (newline)
        (display "delta: ")
        (write-delta delta)
        (newline))
      (test-assert (date=? day1 (date+ day2 delta)))
      (cond
        ((date=? day1 day2)
         (test-assert (dt-equal? (years-delta 0) delta)))
        ((date<? day1 day2)
         (test-assert (<= (time-delta-years delta) 0))
         (test-assert (<= -11 (time-delta-months delta) 0))
         (test-assert (<= -5 (time-delta-weeks delta) 0))
         (test-assert (<= -30 (time-delta-days delta) 0))
         (test-assert (zero? (time-delta-hours delta)))
         (test-assert (zero? (time-delta-minutes delta)))
         (test-assert (zero? (time-delta-seconds delta)))
         (test-assert (zero? (time-delta-nanoseconds delta))))
        (else
         (test-assert (<= 0 (time-delta-years delta)))
         (test-assert (<= 0  (time-delta-months delta) 11))
         (test-assert (<= 0  (time-delta-weeks delta) 5))
         (test-assert (<= 0  (time-delta-days delta) 30))
         (test-assert (zero? (time-delta-hours delta)))
         (test-assert (zero? (time-delta-minutes delta)))
         (test-assert (zero? (time-delta-seconds delta)))
         (test-assert (zero? (time-delta-nanoseconds delta))))))))

(define-syntax test-timestamp
  (syntax-rules ()
    ((_ name ts1 ts2)
     (test-assert name (timestamp-equal? ts1 ts2)))
    ((_ ts1 ts2)
     (test-assert (timestamp-equal? ts1 ts2)))))

(test-group "timestamp+"
  (test-group "Gregorian-timestamp+ has the same rule as date+"
    (test-timestamp (make-timestamp utc-timezone 2021 12 31 0 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (time-delta+ (days-delta -1) (years-delta 1))))
    (test-timestamp (make-timestamp utc-timezone -2020 1 1 0 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone -2021 1 1 0 0 0)
                     (years-delta 1)))
    (test-timestamp (make-timestamp utc-timezone 2021 2 28 0 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 31 0 0 0)
                     (months-delta 1)))
    (test-timestamp (make-timestamp utc-timezone 2021 1 8 0 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (weeks-delta 1)))

    (test-timestamp "months overflow"
                    (make-timestamp utc-timezone 2022 2 1 0 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (months-delta 13)))
    (test-timestamp "days overflow"
                    (make-timestamp utc-timezone 2022 2 1 0 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (days-delta 396))))

  (test-group "addition to UTC timezone"
    (test-timestamp "+1 hour"
                    (make-timestamp utc-timezone 2021 1 1 1 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (hours-delta 1)))
    (test-timestamp "-1 hour"
                    (make-timestamp utc-timezone 2020 12 31 23 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (hours-delta -1)))
    (test-timestamp "+30 hours"
                    (make-timestamp utc-timezone 2021 1 2 6 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (hours-delta 30)))
    (test-timestamp "+1 minute"
                    (make-timestamp utc-timezone 2021 1 1 0 1 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (minutes-delta 1)))
    (test-timestamp "-1 minute"
                    (make-timestamp utc-timezone 2020 12 31 23 59 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (minutes-delta -1)))
    (test-timestamp "+600 minutes"
                    (make-timestamp utc-timezone 2021 1 1 10 0 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (minutes-delta 600)))

    (test-timestamp "+1 second"
                    (make-timestamp utc-timezone 2021 1 1 0 0 1)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (seconds-delta 1)))
    (test-timestamp "-1 second"
                    (make-timestamp utc-timezone 2020 12 31 23 59 59)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (seconds-delta -1)))
    (test-timestamp "+600 seconds"
                    (make-timestamp utc-timezone 2021 1 1 0 10 0)
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 0)
                     (seconds-delta 600))))

      ;; fractional seconds addition
    (test-timestamp "+1.5 second"
                    (make-timestamp utc-timezone 2021 1 1 0 0 2 (* #e1e9 3/4))
                    (timestamp+
                     (make-timestamp utc-timezone 2021 1 1 0 0 1 (* #e1e9 1/4))
                     (time-delta+
                      (seconds-delta 1)
                      (nanoseconds-delta #e5e8))))

    ;; adding hour during transition to DST should skip an hour in local time
  (let ((tz (tz-timezone "Europe/Vilnius")))
    (test-timestamp "Across STD->DST transition"
                    (make-timestamp tz 2025 3 30 4 30 0)
                    (timestamp+
                     (make-timestamp tz 2025 3 30 2 30 0)
                     (hours-delta 1)))
    (test-timestamp "Adding one day across the STD->DST transition"
                    (make-timestamp tz 2025 3 31 2 00 00)
                    (timestamp+
                     (make-timestamp tz 2025 3 30 2 00 00)
                     (days-delta 1)))
    (test-timestamp "Across STD->DST transition, backwards"
                    (make-timestamp tz 2025 3 30 2 30 0)
                    (timestamp+
                     (make-timestamp tz 2025 3 30 4 30 0)
                     (hours-delta -1)))
    (test-timestamp "Subtracting one day across the STD->DST transition"
                    (make-timestamp tz 2025 3 30 2 00 00)
                    (timestamp+
                     (make-timestamp tz 2025 3 31 2 00 00)
                     (days-delta -1)))
    ;; Adding calendar dates into a DST transition will resolve invalid
    ;; time components using the latter offset.
    (test-timestamp "Add calendar day into DST transition"
                    (make-timestamp tz 2025 3 30 4 30 00)
                    (timestamp+
                     (make-timestamp tz 2025 3 29 3 30 00)
                     (days-delta 1)))
    (test-timestamp "Add two calendar days into DST transition"
                    (make-timestamp tz 2025 3 31 3 30 00)
                    (timestamp+
                     (make-timestamp tz 2025 3 29 3 30 00)
                     (days-delta 2)))

      ;; adding hour during transition from DST should keep same local time but set fold flag
    (test-timestamp "Across DST->STD transition"
                    (make-timestamp tz 2025 10 26 3 30 0 0 1)
                    (timestamp+
                     (make-timestamp tz 2025 10 26 3 30 0)
                     (hours-delta 1)))
    (test-timestamp "Adding one day across the DST->STD transition"
                    (make-timestamp tz 2025 10 27 3 30 0)
                    (timestamp+
                     (make-timestamp tz 2025 10 26 3 30 0)
                     (days-delta 1)))
    (test-timestamp "Subtracting one day across the DST->STD transition"
                    (make-timestamp tz 2025 10 26 3 30 0)
                    (timestamp+
                     (make-timestamp tz 2025 10 27 3 30 0)
                     (days-delta -1)))
    (test-timestamp "Across DST->STD transition, backward"
                    (make-timestamp tz 2025 10 26 3 30 0)
                    (timestamp+
                     (make-timestamp tz 2025 10 26 3 30 0 0 1)
                     (hours-delta -1)))
;; check fold flag is cleared when moving past the duplicate region
    (test-timestamp "Exiting folded region"
                    (make-timestamp tz 2025 10 26 4 30 0)
                    (timestamp+
                     (make-timestamp tz 2025 10 26 3 30 0 0 1)
                     (hours-delta 1)))
    (test-timestamp "Crossing folded region"
                    (make-timestamp tz 2025 10 26 3 30 0)
                    (timestamp+
                     (make-timestamp tz 2025 10 26 2 30 0)
                     (hours-delta 2)))
    (test-timestamp "Adding a day to a folded timestamp"
                    (make-timestamp tz 2025 10 27 3 30 0)
                    (timestamp+
                     (make-timestamp tz 2025 10 26 3 30 0 0 1)
                     (days-delta 1)))
    (test-timestamp "Inside folded region"
                    (make-timestamp tz 2025 10 26 3 30 0 0 1)
                    (timestamp+
                     (make-timestamp tz 2025 10 26 3 20 0 0 1)
                     (minutes-delta 10)))
    (test-timestamp "Going into folded region"
                    (make-timestamp tz 2025 10 26 3 30 0 0 1)
                    (timestamp+
                     (make-timestamp tz 2025 10 26 4 30 0)
                     (hours-delta -1)))
  ;; regression test; date addition for old dates in timezon
    (test-timestamp "Timestamp addition for LMT dates"
                    (make-timestamp tz -2020 1 1 0 0 0)
                    (timestamp+
                     (make-timestamp tz -2021 1 1 0 0 0)
                     (years-delta 1)))))

(define (random-timestamp)
  (let ((date (random-day))
        (second-of-day (random-integer 86400))
        (timezone (if (zero? (random-integer 2))
                      (tz-timezone "America/New_York")
                      (tz-timezone "Europe/Vilnius"))))
    (timestamp+ (date+clock-time->timestamp date
                                            (make-clock-time 0 0 0)
                                            timezone
                                            0)
               (seconds-delta second-of-day))))

(test-group "timestamp-difference"
  (do ((i 0 (+ i 1)))
      ((= i 100))
    (let* ((ts1 (random-timestamp))
           (ts2 (random-timestamp))
           (delta (timestamp-difference ts1 ts2)))
      #;(begin
        (display "day 1: ")
        (display (timestamp->iso-8601 ts1))
        (newline)
        (display "day 2: ")
        (display (timestamp->iso-8601 ts2))
        (newline)
        (display "delta: ")
        (write-delta delta)
        (newline))
      (let* ((m1 (timestamp->moment ts1))
             (m2 (timestamp->moment ts2))
             (ts2 (timestamp-in-timezone ts2
                                         (timestamp-timezone ts1)))
             (ts2+ (timestamp+ ts2 delta))
             (m2+ (timestamp->moment ts2+)))
        #;(begin
          (display "day 2 + delta: ")
          (display (timestamp->iso-8601 ts2+))
          (newline)
          (newline))
        (test-assert "moment" (moment=? m1 m2+))
        (cond
          ((moment=? m1 m2)
           (test-assert "zero" (dt-equal? (years-delta 0) delta)))
          ((moment<? m1 m2)
           (test-assert "years<" (<= (time-delta-years delta) 0))
           (test-assert "months<" (<= -11 (time-delta-months delta) 0))
           (test-assert "weeks<" (<= -5 (time-delta-weeks delta) 0))
           (test-assert "days<" (<= -30 (time-delta-days delta) 0))
           (test-assert "hours<" (<= -71 (time-delta-hours delta) 0))
           (test-assert "minutes<" (<= -59 (time-delta-minutes delta) 0))
           (test-assert "seconds<" (<= -59 (time-delta-seconds delta) 0))
           (test-assert "nanoseconds<" (<= #e-1e9 (time-delta-nanoseconds delta) 0)))
          (else
           (test-assert "years>" (>= (time-delta-years delta) 0))
           (test-assert "months>" (<= 0 (time-delta-months delta) 11))
           (test-assert "weeks>" (<= 0 (time-delta-weeks delta) 5))
           (test-assert "days>" (<= 0 (time-delta-days delta) 30))
           (test-assert "hours>" (<= 0 (time-delta-hours delta) 71))
           (test-assert "minutes>" (<= 0 (time-delta-minutes delta) 59))
           (test-assert "seconds>" (<= 0 (time-delta-seconds delta) 59))
           (test-assert "nanoseconds>" (<= 0 (time-delta-nanoseconds delta) #e1e9))))))))

;; misc
(test-assert "current-moment" (moment? (current-moment)))
(test-assert "current-utc-timestamp" (timestamp? (current-utc-timestamp)))
(test-assert "current-system-timestamp" (timestamp? (current-system-timestamp)))

(test-end)
