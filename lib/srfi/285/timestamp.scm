(define-condition-type &timestamp
  (make-timestamp-condition timestamp)
  timestamp-condition?
  (timestamp condition-timestamp))

(define-condition-type &invalid-fold
  (make-invalid-fold-error)
  invalid-fold-error?)

(define-condition-type &invalid-timestamp
  (make-invalid-timestamp-error)
  invalid-timestamp-error?)

(define-condition-type &ambiguous-offset
  (make-ambiguous-offset-error off1 dst1? off2 dst2?)
  ambiguous-offset-error?
  (off1 ambiguous-offset-error:previous-offset)
  (off2 ambiguous-offset-error:next-offset)
  (dst1? ambiguous-offset-error:previous-offset-is-dst?)
  (dst2? ambiguous-offset-error:next-offset-is-dst?))

(define (raise-fold-error who timestamp)
  (raise (condition (make-external-error)
                    (make-message-condition "Invalid fold value")
                    (make-who-condition who)
                    (make-timestamp-condition timestamp)
                    (make-invalid-fold-error))))

(define (raise-ambiguity-error who timestamp before after)
  (raise (condition (make-external-error)
                    (make-message-condition "Invalid timestamp due \
to timezone change")
                    (make-timestamp-condition timestamp)
                    (make-who-condition who)
                    (make-invalid-timestamp-error)
                    (make-ambiguous-offset-error
                     (tzdb-entry-offset before)
                     (tzdb-entry-dst? before)
                     (tzdb-entry-offset after)
                     (tzdb-entry-dst? after)))))

(define-case-checked make-timestamp
  ((timezone year month day hour minute second)
   (make-timestamp timezone year month day hour minute second 0))
  ((timezone year month day hour minute second nanosecond)
   (make-timestamp timezone year month day hour minute second
                   nanosecond 0))
  (((timezone timezone?)
    (year exact-integer?)
    (month exact-integer?)
    (day exact-integer?)
    (hour (lambda (x) (and (exact-integer? x) (<= 0 x 23))))
    (minute (lambda (x) (and (exact-integer? x) (<= 0 x 59))))
    (second (lambda (x) (and (exact-integer? x) (<= 0 x 59))))
    (nanosecond (lambda (x) (and (rational? x) (exact? x)
                                 (<= 0 x #e1e9))))
    (fold (lambda (x) (and (exact-integer? x) (<= 0 x 1)))))
   (date+clock-time->timestamp (make-date year month day)
                               (make-clock-time hour
                                                minute
                                                second
                                                nanosecond)
                               timezone
                               fold)))

(define-case-checked date+clock-time->timestamp
  ((date clock-time timezone)
   (date+clock-time->timestamp date clock-time timezone 0))
  (((date date?)
    (clock-time clock-time?)
    (timezone timezone?)
    (fold (lambda (x) (and (exact-integer? x) (<= 0 x 1)))))
   (cond
     ((utc-offset-timezone? timezone)
       (let ((possible (make-timestamp* date clock-time timezone fold)))
         (cond
           ((= fold 0) possible)
           ((= fold 1)
            (raise-fold-error 'date+clock-time->timestamp possible)))))
     ((tzdb-timezone? timezone)
      (let ((possible (make-timestamp* date clock-time timezone fold)))
        (timestamp-search
         possible
         (lambda (entry)
           (if (eqv? fold 1)
               (raise-fold-error 'date+clock-time->timestamp possible)
               possible))
         (lambda (previous next) possible)
         (lambda (previous next)
           (raise-ambiguity-error 'date+clock-time->timestamp
                                  possible previous next))))))))

(define-checked (timestamp-in-timezone (timestamp timestamp?)
                                       (timezone timezone?))
  (moment->timestamp (timestamp->moment timestamp) timezone))

(define (timestamp-in-timezone* timestamp before timezone)
  (let ((timestamp (date+clock-time->timestamp
                    (utc-offset-timezone (tzdb-entry-offset before))
                    (timestamp-date timestamp)
                    (timestamp-clock-time timestamp))))
    (moment->timestamp (timestamp->moment timestamp) timezone)))

(define-checked (coerce-to-valid-timestamp (timestamp timestamp?))
  (let ((timezone (timestamp-timezone timestamp)))
    (if (utc-offset-timezone? timezone)
        timestamp
        (timestamp-search
         timestamp
         (lambda (ignored) timestamp)
         (lambda (i1 i2) timestamp)
         (lambda (before after)
           ;; XXX: This could be made faster. However, this is a very
           ;; unlikely path.
           (timestamp-in-timezone* timestamp after timezone))))))

(define-checked (valid-timestamp? (timestamp timestamp?))
  (let ((timezone (timestamp-timezone timestamp)))
    (cond
      ((utc-offset-timezone? timezone) #t)
      ((tzdb-timezone? timezone)
       (timestamp-search
        timestamp
        (lambda (x) #t)
        (lambda (x y) #t)
        (lambda (x y) #f))))))

(define-checked (timestamp->utc-posix-time (timestamp timestamp?))
  (let ((moment (timestamp->moment timestamp)))
    (values (moment-second moment)
            (moment-nanosecond moment))))

(define-checked (timestamp-timezone-offset (timestamp timestamp?))
  (let ((timezone (timestamp-timezone timestamp)))
    (cond
      ((utc-offset-timezone? timezone)
       (utc-offset-timezone-delta timezone))
      ((tzdb-timezone? timezone)
       (timestamp-search
        timestamp
        tzdb-entry-offset ;; unambiguous
        (lambda (before after)
          (if (zero? (timestamp-fold timestamp))
              (tzdb-entry-offset before)
              (tzdb-entry-offset after)))
        (lambda (before after)
          (raise-ambiguity-error 'timestamp-timezone-offset
                                 timestamp before after)))))))

(define-checked (timestamp-timezone-dst? (timestamp timestamp?))
  (let ((timezone (timestamp-timezone timestamp)))
    (cond
      ((utc-offset-timezone? timezone) #f)
      (else
       (timestamp-search
        timestamp
        tzdb-entry-dst? ; Unambiguous
        (lambda (before after)
          (let ((fold (timestamp-fold timestamp)))
            (if (zero? fold)
                (tzdb-entry-dst? before)
                (tzdb-entry-dst? after))))
        (lambda (before after)
          (raise-ambiguity-error 'timestamp-timezone-dst?
                                 timestamp before after)))))))

(define (left-pad str c min-length)
  (define pad-size (max 0 (- min-length (string-length str))))
  (if (> pad-size 0)
      (let ((pad (make-string pad-size c)))
        (string-append pad str))
      str))

(define-checked (timestamp->iso-8601 (timestamp timestamp?))
    (define (format-second s ns)
        (let* ((full (round s))
               (full-str (left-pad (number->string full) #\0 2))
               (has-frac (not (zero? ns))))
          (string-append
              full-str
              (if has-frac "." "")
              (if has-frac (format-second-frac ns) ""))))
    (define (format-second-frac n)
        (do ((digits (round n) (/ digits 10)))
            ((> (floor-remainder digits 10) 0) (number->string digits))))
    (define (format-tz dt)
        (unless (= 0 (time-delta-seconds dt))
            (external-error 'timestamp->iso-8601
                            "timezone has second offset"
                            timestamp))
        (if (and (= 0 (time-delta-hours dt))
                 (= 0 (time-delta-minutes dt)))
            "Z"
            (let ((sign (if (< (time-delta-hours dt) 0) "-" "+")))
                        (string-append
                            sign
                            (left-pad (number->string (abs (time-delta-hours dt))) #\0 2)
                            ":"
                            (left-pad (number->string (abs (time-delta-minutes dt))) #\0 2)))))
    (let-values (((h m s ns) (timestamp-clock-values timestamp)))
      (string-append
          (date->iso-8601 (timestamp-date timestamp))
          "T"
          (left-pad (number->string h) #\0 2)
          ":"
          (left-pad (number->string m) #\0 2)
          ":"
          (format-second s ns)
          (format-tz (timestamp-timezone-offset timestamp)))))

(define-checked (timestamp+ (timestamp timestamp?)
                                      (time-delta time-delta?))
  (let ((timezone (timestamp-timezone timestamp)))
    (cond
      ((utc-offset-timezone? timezone)
       (utc-timestamp+ timestamp time-delta))
      ((tzdb-timezone? timezone)
       (reading-tzdb
        (lambda ()
          (let*
              ((date
                (date+ (timestamp-date timestamp)
                        (time-delta+
                         (years-delta
                          (time-delta-years time-delta))
                         (months-delta
                          (time-delta-months time-delta))
                         (weeks-delta
                          (time-delta-weeks time-delta))
                         (days-delta
                          (time-delta-days time-delta)))))
               (timestamp
                ;; TODO: Test that adding e.g. 3 seconds to a folded
                ;; timestamp will still result in a folded timestamp.
                (if (date=? date (timestamp-date timestamp))
                    timestamp
                    (make-timestamp* date
                                     (timestamp-clock-time timestamp)
                                     timezone
                                     0)))
               (offset
                (timestamp-search
                 timestamp
                 tzdb-entry-offset
                 (lambda (e1 e2)
                   (let ((fold (timestamp-fold timestamp)))
                     (if (= fold 0)
                         (tzdb-entry-offset e1)
                         (tzdb-entry-offset e2))))
                 (lambda (previous next)
                   (tzdb-entry-offset previous))))
               (moment
                (utc-timestamp->moment
                 (make-utc-timestamp (timestamp-date timestamp)
                                     (timestamp-clock-time timestamp)
                                     offset)))
               (time-delta (normalize-time-components-to-seconds time-delta))
               (moment
                (moment-add-seconds moment
                                    (time-delta-seconds time-delta)
                                    (time-delta-nanoseconds time-delta))))
              (moment->timestamp moment timezone))))))))

(define (calendar-difference timestamp1 timestamp2)
  (let* ((timestamp2 (timestamp-in-timezone timestamp2
                                            (timestamp-timezone
                                             timestamp1)))
         (cal-delta (date-difference
                     (timestamp-date timestamp1)
                     (timestamp-date timestamp2)))
         (timestamp2+ (timestamp+ timestamp2 cal-delta))
         (moment2+ (timestamp->moment timestamp2+)))
    (values cal-delta moment2+)))

(define-checked (timestamp-difference (timestamp1 timestamp?)
                                      (timestamp2 timestamp?))
  (let ((moment1 (timestamp->moment timestamp1))
        (moment2 (timestamp->moment timestamp2)))
    (define (finish moment2+ cal-delta)
      (time-delta+ cal-delta
                   (normalize-time-components-to-hours
                    (moment-difference moment1 moment2+))))
    (if (moment=? moment1 moment2)
        (days-delta 0)
        (let-values (((cal-delta moment2+)
                      (calendar-difference timestamp1 timestamp2)))
          (let loop ((cal-delta cal-delta)
                     (moment2+ moment2+)
                     (adj-delta (days-delta 0)))
            (cond
              ((or (and (moment<? moment1 moment2)
                        (moment<=? moment1 moment2+))
                   (and (moment>? moment1 moment2)
                        (moment>=? moment1 moment2+)))
               (finish moment2+ cal-delta))
              (else
               ;; moment2 > moment1 but moment2 + D <= moment1
               ;; and the components of D are negative.
               ;; move moment1 towards moment2 by adding a day.
               ;; OR
               ;; moment2 < moment1 but moment2 + D >= moment1
               ;; and the components of D are positive.
               ;; move moment1 towards moment2 by subtracting a day.
               (let*-values (((add-delta)
                              (if (moment<? moment1 moment2)
                                  (days-delta 1)
                                  (days-delta -1)))
                             ((adj-delta) (time-delta+ adj-delta
                                                       add-delta))
                             ((cal-delta moment2+)
                              (calendar-difference (timestamp+
                                                    timestamp1
                                                    adj-delta)
                                                   timestamp2)))
                 (loop cal-delta moment2+ adj-delta)))))))))
