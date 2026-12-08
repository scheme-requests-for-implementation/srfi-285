;;; SPDX-FileCopyrightText: 2024-2026 Arvydas Silanskas
;;; SPDX-License-Identifier: MIT
;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;;
;;; Procedures specifically for UTC timestamps.
;;; These are easier to implement and can be used as the first layer for
;;; general timestamps.

(define-record-type <timestamp>
  (make-timestamp* date time timezone fold)
  timestamp?
  (date timestamp-date)
  (time timestamp-clock-time)
  (timezone timestamp-timezone)
  (fold timestamp-fold))

(define-record-type <utc-offset-timezone>
  (%utc-offset-timezone delta name)
  utc-offset-timezone?
  (delta utc-offset-timezone-delta)
  (name utc-offset-timezone-name))

(define-checked (utc-offset-timezone (delta time-delta?))
  (unless (and (zero? (time-delta-years delta))
               (zero? (time-delta-months delta))
               (zero? (time-delta-weeks delta))
               (zero? (time-delta-days delta)))
    (assertion-violation 'utc-offset-timezone
                         "time delta has calendar components"
                         delta))
  (let* ((hours (time-delta-hours delta))
         (minutes (time-delta-minutes delta))
         (seconds (time-delta-seconds delta))
         (nanoseconds (time-delta-nanoseconds delta))
         (name
          (cond
            ((and (zero? hours) (zero? minutes) (zero? seconds)
                  (zero? nanoseconds))
             "Etc/UTC")
            ((and (zero? minutes) (zero? seconds)
                  (zero? nanoseconds))
             (string-append "Etc/GMT"
                            (if (negative? hours)
                                "+"
                                "-")
                            (number->string (abs hours))))
             (else #f))))
    (%utc-offset-timezone (normalize-time-to-hours delta) name)))

(define utc-timezone (%utc-offset-timezone
                      (hours-delta 0)
                      "Etc/UTC"))
(define gmt-timezone (%utc-offset-timezone
                      (hours-delta 0)
                      "Etc/GMT"))

(define-checked (timestamp-ymd (timestamp timestamp?))
    (date-ymd (timestamp-date timestamp)))
(define-checked (timestamp-year (timestamp timestamp?))
    (date-year (timestamp-date timestamp)))
(define-checked (timestamp-month (timestamp timestamp?))
    (date-month (timestamp-date timestamp)))
(define-checked (timestamp-day (timestamp timestamp?))
    (date-day (timestamp-date timestamp)))

(define-checked (timestamp-clock-values (timestamp timestamp?))
    (clock-time-values (timestamp-clock-time timestamp)))
(define-checked (timestamp-hour (timestamp timestamp?))
    (clock-time-hour (timestamp-clock-time timestamp)))
(define-checked (timestamp-minute (timestamp timestamp?))
    (clock-time-minute (timestamp-clock-time timestamp)))
(define-checked (timestamp-second (timestamp timestamp?))
    (clock-time-second (timestamp-clock-time timestamp)))
(define-checked (timestamp-nanosecond (timestamp timestamp?))
    (clock-time-nanosecond (timestamp-clock-time timestamp)))

(define unix-epoch-rd (date->rata-die (make-date 1970 1 1)))
(define (unix-days->date days)
  (rata-die->date (+ days unix-epoch-rd)))
(define (date->unix-days date)
  (- (date->rata-die date) unix-epoch-rd))

(define (make-utc-timestamp date clock-time offset)
  (make-timestamp* date
                   clock-time
                   (if offset
                       (utc-offset-timezone offset)
                       utc-timezone)
                   0))

(define (moment->utc-timestamp moment timezone)
  ;; NOTE: Does not consider leap seconds.
  (let*-values (((offset) (utc-offset-timezone-delta timezone))
                ((offset) (normalize-time-to-seconds offset))
                ;; Moments are POSIX seconds (UTC seconds), and hence
                ;; we add the offset to get the local time.
                ((moment) (moment-add-seconds moment
                                              (time-delta-seconds offset)
                                              (time-delta-nanoseconds offset)))
                ((seconds) (moment-second moment))
                ((nanoseconds) (moment-nanosecond moment))
                ((minutes seconds) (floor/ seconds 60))
                ((hours minutes) (floor/ minutes 60))
                ((days hours) (floor/ hours 24)))
    (make-timestamp* (unix-days->date days)
                     (make-clock-time hours minutes seconds nanoseconds)
                     timezone
                     0)))

(define (utc-timestamp->moment timestamp)
  (let-values (((h m s ns) (timestamp-clock-values timestamp)))
    (let* ((days (date->unix-days (timestamp-date timestamp)))
           ;; Moments are in POSIX time (UTC seconds), so to convert
           ;; to UTC time the negative of the offset has to be added.
           (offset (time-delta-
                    (normalize-time-to-seconds
                     (utc-offset-timezone-delta
                      (timestamp-timezone timestamp)))))
           (moment (make-moment* (+ (* 60 60 24 days)
                                    (* 60 60 h)
                                    (* 60 m)
                                    s
                                    (time-delta-seconds offset))
                                 ns)))
      (moment-add-seconds moment 0 (time-delta-nanoseconds offset)))))

(define-case-checked posix-time->utc-timestamp
  (((posix-seconds exact-integer?))
   (moment->utc-timestamp
    (make-moment* posix-seconds 0)
    utc-timezone))
  (((posix-seconds exact-integer?)
    (nanoseconds (lambda (x) (and (rational? x) (exact? x) (positive? x)))))
   (moment->utc-timestamp
    (make-moment* posix-seconds nanoseconds)
    utc-timezone)))

(define (gregorian-utc-timestamp+ timestamp time-delta)
  ;; NOTE: this would be more complicated if moments handled leap seconds.
  (let* ((date (gregorian-date+ (timestamp-date timestamp)
                                (time-delta+
                                 (years-delta
                                  (time-delta-years time-delta))
                                 (months-delta
                                  (time-delta-months time-delta))
                                 (weeks-delta
                                  (time-delta-weeks time-delta))
                                 (days-delta
                                  (time-delta-days time-delta)))))
         (timestamp (make-timestamp* date
                                    (timestamp-clock-time timestamp)
                                    (timestamp-timezone timestamp)
                                    0))
         (tz (timestamp-timezone timestamp))
         (moment (utc-timestamp->moment timestamp))
         (time-delta (normalize-time-to-seconds time-delta))
         (moment (moment-add-seconds moment
                                     (time-delta-seconds time-delta)
                                     (time-delta-nanoseconds time-delta))))
    (moment->utc-timestamp moment tz)))
