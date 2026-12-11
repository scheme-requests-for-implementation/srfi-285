;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-FileCopyrightText: 2024-2026 Arvydas Silanskas
;;; SPDX-License-Identifier: MIT

;;; NOTE: Depending on the use case, it might be better for the data
;;; datatype to use Rata Die as its internal representation, instead
;;; of proleptic Gregorian.
(define-record-type <date>
    (make-date* year month day)
    date?
    (year date-year)
    (month date-month)
    (day date-day))

(define (month? x)
  (and (exact-integer? x) (<= 0 x 12)))
(define (weekday? x)
  (and (exact-integer? x) (<= 0 x 6)))

(define-checked (leap-year? (year exact-integer?))
  (cond
    ((not (zero? (floor-remainder year 4))) #f)
    ((not (zero? (floor-remainder year 100))) #t)
    (else (zero? (floor-remainder year 400)))))

(define-checked (days-in-month (year exact-integer?) (month month?))
  (case month
    ((1 3 5 7 8 10 12) 31)
    ((4 6 9 11) 30)
    ((2) (if (leap-year? year)
             29
             28))))

(define-checked (make-date (year exact-integer?)
                           (month month?)
                           (day exact-integer?))
  (let ((max-days (days-in-month year month)))
    (unless (<= 1 day max-days)
      (assertion-violation 'make-date
                           "invalid day"
                           year month day))
    (make-date* year month day)))

(define-checked (date-ymd (d date?))
  (values (date-year d) (date-month d) (date-day d)))

(define-checked (make-iso-week-date (y exact-integer?)
                                    (w exact-integer?)
                                    (d (lambda (x) 
                                         (and (exact-integer? w)
                                              (<= 1 d 7)))))
  ;; The first week of an ISO year is the week that has January
  ;; 4th.
  (unless (<= 1 w (weeks-in-iso-year y))
    (assertion-violation 'make-iso-date
                         "invalid week number"
                         w
                         y))
  (let* ((date-with-first-week (make-date y 1 4))
         (weekday-of-january-4th (date-iso-weekday
                                  date-with-first-week)))
    (date+ date-with-first-week
           (time-delta+
            (weeks-delta (- w 1))
            (days-delta (- d weekday-of-january-4th))))))

(define-checked (date-iso-week-ywd (date date?))
  (values (date-iso-week-year date)
          (date-iso-week date)
          (date-iso-weekday date)))

(define-checked (date-iso-weekday (date date?))
  (let*-values (((year month day) (date-ymd date))
                ((num) (zeller-congruence year month day))
                ;; Zeller's congruence returns 0 as saturday,
                ;; need to shift so that 0 is sunday
                ((num) (floor-remainder (+ num 6) 7)))
    ;; convert from [0 sunday,  6  saturday] to [1 monday, 7 sunday]
    (if (zero? num)
        7
        num)))

;; https://en.wikipedia.org/wiki/Zeller%27s_congruence
(define (zeller-congruence year month day)
  ;; variables named to match formula in wiki page
  (let* ((q day)
         (m (if (>= month 3) month (+ month 12)))
         (adjYear (if (>= month 3) year (- year 1)))
         (K (floor-remainder adjYear 100))
         (J (floor-quotient adjYear 100)))
    (floor-remainder
     (+ q
        (floor-quotient (* 13 (+ m 1))
                        5)
        K
        (floor-quotient K 4)
        (floor-quotient J 4)
        (- (* 2 J)))
     7)))

(define (days-since-year-start date)
  (let*-values (((year month day) (date-ymd date))
                ((month-days) (vector-ref '#(0 31 59 90
                                             120 151 181 212
                                             243 273 304 334)
                                          (- month 1)))
                ((days) (+ month-days day)))
    (cond
      ((< month 3) days)
      ((leap-year? year) (+ days 1))
      (else days))))

(define (apply-days-after-year-start year days)
  (let loop ((days days)
             (month 1))
    (let ((d (days-in-month year month)))
      (if (> days d)
          (loop (- days d) (+ 1 month))
          (make-date* year month days)))))

(define-checked (date-iso-week-year (date date?))
  (let-values (((year month day) (date-ymd date)))
    ;; The first week of the year is the one with January 4th in it.
    ;; Take care of the easy cases first.
    (cond
      ((< 1 month 12) year)
      ((and (= month 1) (< day 4))
       ;; January 3rd is in the previous year if it appears on a
       ;; Sunday. January 2nd is in the previous year if it appears on
       ;; a Saturday or Sunday. January 1st is in the previus year if
       ;; it appears on a Friday, Saturday, or Sunday.
       (let ((weekday (date-iso-weekday date)))
         (cond
           ((or (and (= day 3) (= weekday 7))
                (and (= day 2) (>= weekday 6))
                (and (= day 1) (>= weekday 5)))
            (- year 1))
           (else year))))
      ((and (= month 12) (>= day 29))
       ;; December 29th is in the previous year if it falls on a
       ;; Monday. December 30th is in the previous year if it falls on
       ;; a Monday or Tuesday. Decmeber 31st is in the previous year if it
       ;; falls on a Monday, Tuesday, or Wednesday.
       (let ((weekday (date-iso-weekday date)))
         (cond
           ((or (and (= day 29) (= weekday 1))
                (and (= day 30) (<= weekday 2))
                (and (= day 31) (<= weekday 3)))
            (+ year 1))
           (else year))))
      (else year))))

(define (weeks-in-iso-year year)
  (define (week-of-december-31st year)
    (modulo (+ year
               (floor-quotient year 4)
               (- (floor-quotient year 100))
               (floor-quotient year 400))
            7))
  (let ((this-year (week-of-december-31st year))
        (prev-year (week-of-december-31st (- year 1))))
    (if (or (= this-year 4) (= prev-year 3))
        53
        52)))

(define-checked (date-iso-week (date date?))
  (let* ((year (date-year date))
         (day (days-since-year-start date))
         (weekday (date-iso-weekday date))
         (week (floor-quotient (+ 10 (- day weekday))
                               7)))
    (if (zero? week)
        (weeks-in-iso-year (- year 1))
        (let ((weeks (weeks-in-iso-year year)))
          (if (> week weeks)
              1
              week)))))

;; returns two values -- week year and week number for the given date
(define (date-iso-week* date)
  ;; 3 cases to consider
  ;; if it's <= 3rd jan, it might belong to last year's week year
  ;; if it's >= 29 dec, it might belong to next year's week year
  ;; or it is this year's week year
  (define-values (year month day) (date-ymd date))
  (define weekday (date-iso-weekday date))
  (define year-offset
    (cond
      ((and (= month 1) (<= day 3) (>= (- weekday day) 4)) -1)
      ((and (= month 12) (>= day 29) (>= (- day weekday) 28)) 1)
      (else 0)))

  (case year-offset
    ((1)
     (values (+ 1 year) 1))
    ((-1)
     (let* ((day-of-week-on-jan1 (date-iso-weekday (make-date* (- (date-year date) 1) 1 1)))
            ;; first week is the one which has first thursday in the new year
            ;; offset is amount to add to `days` (1-based day of year) to make
            ;; relative to monday of first week
            (offset (if (<= day-of-week-on-jan1 4)
                        (- day-of-week-on-jan1 2)
                        (- day-of-week-on-jan1 9)))
            (day-count (+ offset
                          (if (leap-year? (- year 1)) 366 365)
                          day)))
       (values (- year 1)
               (+ 1 (floor-quotient day-count 7)))))
    (else
      (let* ((day-of-week-on-jan1 (date-iso-weekday (make-date* (date-year date) 1 1)))
             ;; first week is the one which has first thursday in the new year
             ;; offset is amount to add to `days` (1-based day of year) to make
             ;; relative to monday of first week (which could be in prev year):
             ;; - Jan 1 is Mon-Thu: the first week contains Jan 1
             ;; - Jan 1 is Fri-Sun: the first week starts on Jan (10-wd)
             (offset (if (<= day-of-week-on-jan1 4)
                         (- day-of-week-on-jan1 2)
                         (- day-of-week-on-jan1 9)))
             (day-count (+ (days-since-year-start date) offset)))
        (values year
                (+ 1 (floor-quotient day-count 7)))))))

(define (left-pad str c min-length)
  (define pad-size (max 0 (- min-length (string-length str))))
  (if (> pad-size 0)
      (let ((pad (make-string pad-size c)))
        (string-append pad str))
      str))

(define-checked (date->iso-8601 (date date?))
  (let-values (((y m d) (date-ymd date)))
    (string-append
      (if (< y 0) "-" "")
      (left-pad (number->string (abs y)) #\0 4)
      "-"
      (left-pad (number->string m) #\0 2)
      "-"
      (left-pad (number->string d) #\0 2))))

(define (make-transitive binary-predicate)
  (lambda (x y . rest)
    (let loop ((x x) (y y) (rest rest))
      (and (binary-predicate x y)
           (or (null? rest)
               (loop y (car rest) (cdr rest)))))))

(define-checked (%date=? (date1 date?) (date2 date?))
  (let-values (((y1 m1 d1) (date-ymd date1))
               ((y2 m2 d2) (date-ymd date2)))
    (and (= y1 y2) (= m1 m2) (= d1 d2))))
(define date=? (make-transitive %date=?))

(define-checked (%date<? (date1 date?) (date2 date?))
  (let-values (((y1 m1 d1) (date-ymd date1))
               ((y2 m2 d2) (date-ymd date2)))
    (cond
      ((< y1 y2) #t)
      ((> y1 y2) #f)
      ((< m1 m2) #t)
      ((> m1 m2) #f)
      (else (< d1 d2)))))
(define date<? (make-transitive %date<?))

(define-checked (%date<=? (date1 date?) (date2 date?))
  (let-values (((y1 m1 d1) (date-ymd date1))
               ((y2 m2 d2) (date-ymd date2)))
    (cond
      ((< y1 y2) #t)
      ((> y1 y2) #f)
      ((< m1 m2) #t)
      ((> m1 m2) #f)
      (else (<= d1 d2)))))
(define date<=? (make-transitive %date<=?))

(define-checked (%date>? (date1 date?) (date2 date?))
  (let-values (((y1 m1 d1) (date-ymd date1))
               ((y2 m2 d2) (date-ymd date2)))
    (cond
      ((> y1 y2) #t)
      ((< y1 y2) #f)
      ((> m1 m2) #t)
      ((< m1 m2) #f)
      (else (> d1 d2)))))
(define date>? (make-transitive %date>?))

(define-checked (%date>=? (date1 date?) (date2 date?))
  (let-values (((y1 m1 d1) (date-ymd date1))
               ((y2 m2 d2) (date-ymd date2)))
    (cond
      ((> y1 y2) #t)
      ((< y1 y2) #f)
      ((> m1 m2) #t)
      ((< m1 m2) #f)
      (else (>= d1 d2)))))
(define date>=? (make-transitive %date>=?))

;; helpers for converting between iso date and rata / julian
(define days/4y   (+ (* 4 365) 1))
(define days/100y (+ (* 100 365) 24))
(define days/400y (+ (* 4 days/100y) 1))

;; handles only dates with positive year
(define (date->rata-die* date)
  (define (rd-for-year year)
    (let* (;; subtract the precalculated days of current year; those will be added by days-since-year-start
           (curr-year-adjust (if (leap-year? year) -366 -365))
           (part400s (* days/400y (floor-quotient year 400)))
           (year (floor-remainder year 400))
           (part100s (* days/100y (floor-quotient year 100)))
           (year (floor-remainder year 100))
           (part4s (* days/4y (floor-quotient year 4)))
           (year (floor-remainder year 4))
           (rest (* year 365)))
        (+ part400s part100s part4s rest curr-year-adjust)))
  (let ((year (date-year date)))
    (+ (rd-for-year year) (days-since-year-start date))))

(define-checked (date->rata-die (date date?))
  (let ((year (date-year date)))
    (if (>= year 0)
        (date->rata-die* date)
        ;; slowpath for negative date: compute n such that n*400 + year > 0
        ;; then the result is difference between rd of n*400 + 1 and n*400 + year
        (let* ((month (date-month date))
               (day (date-day date))
               (n (+ 1 (floor-quotient (abs year) 400)))
               (rd1 (date->rata-die* (make-date (+ year (* n 400)) month day)))
               (rd2 (date->rata-die* (make-date (+ 1 (* n 400)) 1 1))))
          (+ 1 (- rd1 rd2))))))

;; handles only positive RD
(define (rata-die->date* rd)
  (define (floor-quotient/capped num denom max)
      (let ((v (floor-quotient num denom)))
        (min v max)))
  (define (floor-remainder/capped num denom max)
      (let* ((v (floor-quotient num denom))
             (v (min v max)))
        (- num (* v denom))))
  (let* ((rd (- rd 1))
         (part400s (* 400 (floor-quotient rd days/400y)))
         (rd (floor-remainder rd days/400y))
         (part100s (* 100 (floor-quotient/capped rd days/100y 3)))
         (rd (floor-remainder/capped rd days/100y 3))
         (part4s (* 4 (floor-quotient/capped rd days/4y 24)))
         (rd (floor-remainder/capped rd days/4y 24))
         (rest (floor-quotient/capped rd 365 3))
         (rd (floor-remainder/capped rd 365 3))
         (year (+ part400s part100s part4s rest)))
    (apply-days-after-year-start (+ 1 year) (+ 1 rd))))

(define-checked (rata-die->date (rd exact-integer?))
  (if (>= rd 1)
      (rata-die->date* rd)
      ;; slowpath for rd less than 1: compute n such that n*days/400y + rd > 0
      ;; then the result is computing date for n*days/400y + rd and
      ;; moving result's year value backwards by n * 400
      (let* ((n (+ 1 (floor-quotient (abs rd) days/400y)))
             (date* (rata-die->date* (+ (* n days/400y) rd)))
             (year (- (date-year date*) (* n 400))))
        (make-date* year (date-month date*) (date-day date*)))))

(define mjd-rd-offset (- 2400000 1721424))
(define unix-epoch-rd (date->rata-die (make-date 1970 1 1)))

(define-checked (date->mjd (date date?))
  (- (date->rata-die date) mjd-rd-offset))

(define-checked (mjd->date (mjd exact-integer?))
  (rata-die->date (+ mjd-rd-offset mjd)))

(define (day-name->weekday name)
  (case name
    ((monday) 1)
    ((tuesday) 2)
    ((wednesday) 3)
    ((thursday) 4)
    ((friday) 5)
    ((saturday) 6)
    ((sunday) 7)
    (else (assertion-violation
           'day-name->weekday
           "not a weekday"
           name))))

(define-checked (first-in-month (year exact-integer?)
                                (month month?)
                                (weekday weekday?))
  (let ((first-weekday (date-iso-weekday (make-date year month 1))))
    (cond
      ((< weekday first-weekday)
       ;; The first day is next week.
       (+ 8 (- weekday first-weekday)))
      (else
       (+ 1 (- weekday first-weekday))))))

(define-checked (last-in-month (year exact-integer?)
                               (month month?)
                               (weekday weekday?))
  (let* ((last-day (days-in-month year month))
         (day-of-week (date-iso-weekday (make-date year month last-day))))
    (if (< weekday day-of-week)
        (- last-day (- day-of-week weekday))
        (+ (- last-day 7)
           (- weekday day-of-week)))))

(define-checked (nth-in-month (year exact-integer?)
                              (month month?)
                              (weekday weekday?)
                              (number-of-weeks exact-integer?))
  (let* ((day (first-in-month year month weekday))
         (day (+ day (* 7 (- number-of-weeks 1)))))
    (and (<= day (days-in-month year month))
         day)))

(define-checked (date+ (date date?) (time-delta time-delta?))
    (unless (and (zero? (time-delta-hours time-delta))
                 (zero? (time-delta-minutes time-delta))
                 (zero? (time-delta-seconds time-delta))
                 (zero? (time-delta-nanoseconds time-delta)))
        (assertion-violation 'date+
                             "time-delta cannot have calendar components"
                             time-delta))
    (let*-values
        (((y m d) (date-ymd date))
         ((y+) (time-delta-years time-delta))
         ((m+) (time-delta-months time-delta))
         ((w+) (time-delta-weeks time-delta))
         ((d+) (time-delta-days time-delta))
         ((y) (+ y y+))
         ((y m) (add-months y m m+))
         ((d) (min d (days-in-month y m)))
         ((date*) (add-days y m d (+ (* 7 w+) d+))))
      date*))

;; adds months, performs carry over if necessary, returns (values year month)
(define (add-months year month month+)
    (let*-values
        (((m) (+ (- month 1) month+))
         ((y+ m) (truncate/ m 12))
         ((y+ m) (if (< m 0)
                     (values (- y+ 1) (+ m 12))
                     (values y+ m)))
         ((m) (+ 1 m)))
      (values (+ year y+) m)))

;; adds days, performs carry over if necessary, returns date
(define (add-days year month day day+)
    (if (= day+ 0)
        (make-date year month day)
        (let* ((date (make-date year month day))
                   (rtd (date->rata-die date))
                   (rtd (+ day+ rtd))
                   (date (rata-die->date rtd)))
              date)))

(define-checked (date-difference (date1 date?) (date2 date?))
  ;; Calculate TD such that date1 = date2 + TD.
  (cond
    ((date=? date1 date2) (seconds-delta 0))
    ((date<? date2 date1)
     (let* ((dy (- (date-year date1) (date-year date2)))
            (dy (if (date>? (date+ date2 (years-delta dy))
                            date1)
                    (- dy 1)
                    dy))
            (date2 (date+ date2 (years-delta dy)))
            (dm (let loop ((dm 0))
                  (if (date>? (date+ date2 (months-delta (+ dm 1)))
                              date1)
                      dm
                      (loop (+ dm 1)))))
            (date2 (date+ date2 (months-delta dm)))
            (dd (- (date->rata-die date1) (date->rata-die date2))))
       (time-delta+ (years-delta dy)
                    (months-delta dm)
                    (days-delta dd))))
    (else ;; (date>? date2 date1) aka (date<? date1 date2)
     (let* ((dy (- (date-year date1) (date-year date2)))
            (dy (if (date<? (date+ date2 (years-delta dy))
                            date1)
                    (+ dy 1)
                    dy))
            (date2 (date+ date2 (years-delta dy)))
            (dm (let loop ((dm 0))
                  (if (date<? (date+ date2 (months-delta (- dm 1)))
                              date1)
                      dm
                      (loop (- dm 1)))))
            (date2 (date+ date2 (months-delta dm)))
            (dd (- (date->rata-die date1) (date->rata-die date2))))
       (time-delta+ (years-delta dy)
                    (months-delta dm)
                    (days-delta dd))))))
