;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define (%timestamp<? ts1 ts2)
  ;; Compare timestamps elementwise. This *does not* consider fold values,
  ;; etc. This is only used to search entry vectors for entries that
  ;; correspond to the offset for the timestamp.
  (let ((date1 (timestamp-date ts1))
        (date2 (timestamp-date ts2)))
    (or (date<? date1 date2)
        (and (date=? date1 date2)
             (let*-values (((h1 m1 s1 ns1) (timestamp-clock-values ts1))
                           ((h2 m2 s2 ns2) (timestamp-clock-values ts2))
                           ((s1) (+ (* 60 60 h1) (* 60 m1) s1))
                           ((s2) (+ (* 60 60 h2) (* 60 m2) s2)))
               (or (< s1 s2)
                   (and (= s1 s2)
                        (< ns1 ns2))))))))

(define (%timestamp=? ts1 ts2)
  (let ((date1 (timestamp-date ts1))
        (date2 (timestamp-date ts2)))
    (and (date=? date1 date2)
         (let-values (((h1 m1 s1 ns1) (timestamp-clock-values ts1))
                      ((h2 m2 s2 ns2) (timestamp-clock-values ts2)))
           (and (= h1 h2)
                (= m1 m2)
                (= s1 s2)
                (= ns1 ns2))))))

(define (%timestamp<=? ts1 ts2)
  (or (%timestamp=? ts1 ts2)
      (%timestamp<? ts1 ts2)))

(define (timestamp-in-entry? timestamp entry)
  (let ((start (tzdb-entry-local-timestamp-start entry))
        (end (tzdb-entry-local-timestamp-end entry)))
    (and (or (not start) (%timestamp<=? start timestamp))
         (or (not end) (%timestamp<? timestamp end)))))

(define (timestamp-between-entries? timestamp e1 e2)
  (and (%timestamp<=? (tzdb-entry-local-timestamp-end e1)
                      timestamp)
       (%timestamp<? timestamp
                     (tzdb-entry-local-timestamp-start e2))))

(define (timestamp<entry? timestamp entry)
  (%timestamp<? timestamp (tzdb-entry-local-timestamp-start entry)))
(define (timestamp>entry? timestamp entry)
  (%timestamp<? (tzdb-entry-local-timestamp-end entry) timestamp))

(define (timestamp-after-entries? timestamp entries)
  (let ((last (vector-ref entries (- (vector-length entries) 1))))
    (%timestamp<=? (tzdb-entry-local-timestamp-start last)
                   timestamp)))

(define (timestamp-search/entries timestamp
                                  entries
                                  unambiguous
                                  fold
                                  invalid)
  (let loop ((l 0) (r (vector-length entries)))
    (if (< r l)
        (raise (condition (make-assertion-violation)
                          (make-who-condition 'timestamp-search/entries)
                          (make-irritants-condition
                           (list timestamp entries))))
        (let* ((i (+ l (floor-quotient (- r l) 2)))
               (entry (vector-ref entries i))
               (before (and (positive? i)
                            (vector-ref entries (- i 1))))
               (after (and (< i (vector-length entries))
                           (vector-ref entries (+ i 1)))))
          (cond
            ((timestamp-in-entry? timestamp entry)
             ;; Timestamp is in this entry. Check for folds.
             (cond
               ((and before (timestamp-in-entry? timestamp before))
                (fold before entry))
               ((and after (timestamp-in-entry? timestamp after))
                (fold entry after))
               (else (unambiguous entry))))
            ;; These two cases handle invalid timestamps.
            ((and before
                  (timestamp-between-entries? timestamp before entry))
             (invalid before entry))
            ((and after
                  (timestamp-between-entries? timestamp entry after))
             (invalid entry after))
            ((timestamp<entry? timestamp entry)
             (loop l (- i 1)))
            ((timestamp>entry? timestamp entry)
             (loop (+ i 1) r))
            (else
             (raise (condition (make-assertion-violation)
                               (make-who-condition 'timestamp-search/entries)
                               (make-irritants-condition
                                (list timestamp entries))))))))))

(define (timestamp-search/tzrules timestamp
                                  tzrule
                                  unambiguous
                                  fold
                                  invalid)
  (let loop ((cursor (dst-cursor tzrule
                                 (timestamp-year timestamp)
                                 0
                                 (northern-hemisphere-dst-rules?
                                  tzrule))))
    (let ((entry (entry-here cursor))
          (before (entry-here (previous-cursor cursor)))
          (after (entry-here (next-cursor cursor))))
      (cond
        ((timestamp-in-entry? timestamp entry)
         (cond
           ((timestamp-in-entry? timestamp before)
            (fold before entry))
           ((timestamp-in-entry? timestamp after)
            (fold entry after))
           (else (unambiguous entry))))
        ((timestamp-between-entries? timestamp before entry)
         (invalid before entry))
        ((timestamp-between-entries? timestamp entry after)
         (invalid entry after))
        ((timestamp<entry? timestamp entry)
         (loop (previous-cursor cursor)))
        ((timestamp>entry? timestamp entry)
         (loop (next-cursor cursor)))
        (else
         (raise (condition (make-assertion-violation)
                           (make-who-condition 'timestamp-search/tzrules)
                           (make-irritants-condition
                            (list timestamp tzrule)))))))))

(define (timestamp-search timestamp unambiguous fold invalid)
  ;; Search the entry vector for the set of possible entries that would
  ;; correspond to the timestamp.
  ;; 
  ;; There are three situations:
  ;;
  ;; 1. A timestamp that corresponds unambiguously to one entry.
  ;;    That entry is returned as a vector of one element.
  ;; 2. A timestamp that is ambiguous due to a clock falling back.
  ;;    The entries are returned as a vector of two elements.
  ;; 3. A timestamp that is invalid, due to a clock springing forward.
  ;;    The entries are returned as a vector of two elements.
  (let* ((timezone (timestamp-timezone timestamp))
         (entries (tzdb-timezone-offset-ranges timezone))
         (tzrule (tzdb-timezone-tzrule timezone)))
    (cond
      ((= 1 (vector-length entries))
       (let ((entry (vector-ref entries 0)))
         (unambiguous entry)))
      ((and tzrule (timestamp-after-entries? timestamp entries))
       (timestamp-search/tzrules timestamp
                                 tzrule
                                 unambiguous
                                 fold
                                 invalid))
       (else
        (timestamp-search/entries timestamp
                                  entries
                                  unambiguous
                                  fold
                                  invalid)))))

(define-checked (timestamp->moment (timestamp timestamp?))
  (let ((timezone (timestamp-timezone timestamp)))
    (cond
      ((utc-offset-timezone? timezone)
       (utc-timestamp->moment timestamp))
      ((tzdb-timezone? timezone)
       (reading-tzdb
        (lambda ()
          (define (convert entry)
            (utc-timestamp->moment (make-timestamp*
                                    (timestamp-date timestamp)
                                    (timestamp-clock-time timestamp)
                                    (utc-offset-timezone
                                     (tzdb-entry-offset entry))
                                    0)))
         (timestamp-search
          timestamp
          convert ;; Unambiguous timestamp.
          (lambda (before after)
            ;; Ambiguous due to a clock falling back.
            (let ((fold (timestamp-fold timestamp)))
              (if (zero? fold)
                  (convert before)
                  (convert after))))
          (lambda (before after)
            ;; Invalid timestamp: the clock sprung forward.
            ;; Treat the invalid time as if the clock did not spring
            ;; forward.
            (convert before)))))))))
