;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define (entry-for-moment moment ranges)
  ;; Calculate the TZDB entry for a moment in the database. This does not
  ;; calculate the entry using the automatic DST rules.
  (let loop ((l 0) (r (vector-length ranges)))
    (if (< r l)
        (raise (condition (make-assertion-violation)
                          (make-who-condition 'entry-for-moment)
                          (make-irritants-condition (list moment ranges))))
        (let* ((i (+ l (floor-quotient (- r l) 2)))
               (entry (vector-ref ranges i))
               (start (tzdb-entry-moment-start entry))
               (end (tzdb-entry-moment-end entry)))
          (cond
            ((and (or (not start) (moment<=? start moment))
                  (or (not end) (moment<? moment end)))
             i)
            ((and start (moment<? moment start))
             (loop l (- i 1)))
            ((and end (moment<=? end moment))
             (loop (+ i 1) r))
            (else
             (raise (condition (make-assertion-violation)
                               (make-who-condition 'entry-for-moment)
                               (make-irritants-condition (list moment ranges))))))))))

(define (delta-time-change delta-before delta-here)
  ;; Calculate the time change in seconds between two time deltas.
  (if (not delta-before)
      (seconds-delta 0)
      (normalize-time-components-to-seconds
       (time-delta- delta-here delta-before))))

(define (moment-after-last-entry? moment timezone)
  (let* ((ranges (tzdb-timezone-offset-ranges timezone))
         (entry (vector-ref ranges (- (vector-length ranges) 1)))
         (moment* (tzdb-entry-moment-start entry)))
    (moment>=? moment moment*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Main implementation of moment->timestamp
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (entries-for-moment/tzrules moment timezone)
  (let loop ((cursor (dst-cursor (tzdb-timezone-tzrule timezone)
                                 (timestamp-year
                                  (moment->utc-timestamp
                                   moment
                                   (utc-timezone)))
                                 0
                                 (northern-hemisphere-dst-rules? tzrule))))
    (let* ((entry (entry-here cursor))
           (moment-start (tzdb-entry-moment-start entry))
           (moment-end (tzdb-entry-moment-end entry)))
      (cond
        ((moment<? moment moment-start)
         (loop (previous-cursor cursor)))
        ((moment<=? moment-end moment)
         (loop (next-cursor cursor)))
        (else
         (values (entry-here (previous-cursor cursor))
                 entry))))))

(define (entries-for-moment moment timezone)
  (let ((ranges (tzdb-timezone-offset-ranges timezone)))
    (cond
      ((= 1 (vector-length ranges))
       (values #f (vector-ref ranges 0)))
      ((and (tzdb-timezone-tzrule timezone)
           (moment-after-last-entry? moment timezone))
       (entries-for-moment/tzrules moment timezone))
      (else
       (let ((i (entry-for-moment moment ranges)))
         (values (and (positive? i)
                      (vector-ref ranges (- i 1)))
                 (vector-ref ranges i)))))))

(define-checked (moment->timestamp (moment moment?)
                                   (timezone timezone?))
  (cond
    ((utc-offset-timezone? timezone)
     (moment->utc-timestamp moment timezone))
    ((tzdb-timezone? timezone)
     (reading-tzdb
       (lambda ()
         (define-values (previous entry)
           (entries-for-moment moment timezone))
         (define ts
           (moment->utc-timestamp moment
                                  (utc-offset-timezone
                                   (tzdb-entry-offset entry))))
         (define (finish fold)
           (make-timestamp* (timestamp-date ts)
                            (timestamp-clock-time ts)
                            timezone
                            fold))
         (if (not previous)
             ;; Special case: first entry. There can never be a fold.
             (finish 0)
             (let* ((start (tzdb-entry-local-timestamp-start entry))
                    (time-change
                     (delta-time-change (tzdb-entry-offset previous)
                                        (tzdb-entry-offset entry))))
              (if (negative? (time-delta-seconds time-change))
                  ;; Time fell back. Hence, we need to know if we
                  ;; set the fold value or not.
                  (let ((difference-in-fall-back
                        (normalize-time-components-to-seconds
                         (time-delta- (moment-difference
                                       moment
                                       (tzdb-entry-moment-start entry))
                                      time-change))))
                    (if (negative? (time-delta-seconds
                                    difference-in-fall-back))
                        (finish 1)
                        (finish 0)))
                  ;; Time did not fall back, so there can be no fold.
                  (finish 0)))))))))
