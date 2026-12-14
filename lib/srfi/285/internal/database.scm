;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define string-comparator
  (make-comparator string? string=? string<? string-hash))

;; NOTE: Don't use GMT here, because localization will treat "UTC"
;; and "GMT" differently.
(define timezone-table
  (let ((table (make-hash-table string-comparator)))
    (for-each (lambda (utc-timezone-name)
                (hash-table-set! table utc-timezone-name utc-timezone))
              '("UTC" "Universal" "UCT" "Etc/UTC" "Zulu" "Etc/Zulu"
                "Etc/UTC" "Etc/UCT" "Etc/Universal"))
    (for-each (lambda (gmt-timezone-name)
                (hash-table-set! table gmt-timezone-name gmt-timezone))
              '("GMT" "GMT+0" "GMT-0" "GMT0" "Greenwich"
                "Etc/GMT" "Etc/GMT+0" "Etc/GMT-0" "Etc/GMT0" "Etc/Greenwich"))
    (for-each (lambda (utc-offset-hour)
                (let ((timezone (utc-offset-timezone
                                 (hours-delta utc-offset-hour))))
                  (hash-table-set! table
                                   (utc-offset-timezone-name timezone)
                                   timezone)))
              '(1 10 11 12 13 14 2 3 4 5 6 7 8 9
                -1 -10 -11 -12 -2 -3 -4 -5 -6 -7 -8 -9))
    table))

(define system-timezone-variable #f)
(define last-refresh #f)

(define (tz-timezones)
  (accessing-cache
   (lambda ()
     (hash-table-keys timezone-table))))

(define-record-type <tzdb-entry>
  (tzdb-entry moment-start moment-end
              local-timestamp-start local-timestamp-end
              offset dst?)
  tzdb-entry?
  ;; the start/end entries for moments or timestamps may be #f if that
  ;; entry is the beginning/end of the fixed transitions.
  (moment-start tzdb-entry-moment-start)
  (moment-end tzdb-entry-moment-end)
  (local-timestamp-start tzdb-entry-local-timestamp-start)
  (local-timestamp-end tzdb-entry-local-timestamp-end)
  (offset tzdb-entry-offset)
  (dst? tzdb-entry-dst?))

(define-record-type <tzrule>
  (tzrule std-name std-offset dst-transition
          dst-name dst-offset std-transition)
  tzrule?
  (std-name tzrule-std-name)
  (std-offset tzrule-std-offset)
  (dst-transition tzrule-dst-transition)
  (dst-name tzrule-dst-name)
  (dst-offset tzrule-dst-offset)
  (std-transition tzrule-std-transition))

(define-record-type <tzdb-timezone>
  (%make-tzdb-timezone name
                       offset-ranges
                       tzrule)
  tzdb-timezone?
  (name tzdb-timezone-name)
  (offset-ranges tzdb-timezone-offset-ranges
          set-tzdb-timezone-offset-ranges!)
  (tzrule tzdb-timezone-tzrule
          set-tzdb-timezone-tzrule!))

(define (convert-offset offset)
  ;; Convert offset to a time-delta object, if the offset exists.
  (and offset
       ;; NOTE: In TZ strings, the sign has the opposite meaning than
       ;; the usual UTC offset.
       (let ((sign (if (tz-offset-sign-negative? offset)
                       1
                       -1)))
         (time-delta+ (hours-delta (* sign (tz-offset-hour offset)))
                      (minutes-delta (* sign (tz-offset-minute offset)))
                      (seconds-delta (* sign (tz-offset-second offset)))))))

(define (get-tzrule footer)
  (and footer
       (tzrule (tz-string-stdname footer)
               (convert-offset (tz-string-stdoffset footer))
               (tz-string-change-to-dst footer)
               (tz-string-dstname footer)
               (convert-offset (tz-string-dstoffset footer))
               (tz-string-change-to-std footer))))

(define (make-entry posix-start posix-end
                    offset dst?)
  (define offset-timezone
    (utc-offset-timezone (seconds-delta offset)))
  (define (posix-time->moment time)
    (cond
      ((not time) #f)
      ((exact-integer? time) (make-moment* time 0))
      (else (assertion-violation 'make-entry
                                 "invalid time in entry"
                                 time))))
  (define (moment->utc-timestamp* moment)
    (and moment
         (moment->utc-timestamp moment offset-timezone)))
  (let ((moment-start (posix-time->moment posix-start))
        (moment-end (posix-time->moment posix-end)))
    (tzdb-entry moment-start
                moment-end
                (and moment-start (moment->utc-timestamp*
                                   moment-start))
                (and moment-end (moment->utc-timestamp*
                                 moment-end))
                (utc-offset-timezone-delta offset-timezone)
                dst?)))

(define (update-tzdb-timezone! old-data timezone-path)
  ;; TODO: Test that a single transition timezone will work.
  (let*-values (((header first transitions leap-seconds footer)
                 (read-tzif-simple timezone-path))
                ((transitions)
                 ;; Convert transitions into POSIX time (aka UTC
                 ;; seconds).
                 (remove-leap-seconds transitions
                                      (tzif-leap-seconds-record-vector
                                       leap-seconds)))
                ((offset-ranges)
                 (make-vector (+ 1 (vector-length transitions)))))
    ;; How the offset ranges work:
    ;; The first element of the offset ranges applies from all of time
    ;; before it to its end moment. In almost all cases, this is the
    ;; LMT of that timezone.
    ;;
    ;; The last element applies to all of time after its start moment,
    ;; unless there is a TZ rule. Then the TZ rule will automatically
    ;; calculate the transitions (using POSIX rules) for all of time.
    ;;
    ;; The first moment of an intermediate range is the last moment of
    ;; the previous range, and the last moment of an intermediate range
    ;; is the first moment of the next range. The timestamps correspond
    ;; to the moments, but are in local UTC offsets.
    (cond
      ((zero? (vector-length transitions))
       (vector-set! offset-ranges 0
                    (make-entry #f #f
                                (tzif-transition-offset first)
                                (tzif-transition-dst? first))))
      (else
       (vector-set! offset-ranges 0
                    (make-entry #f
                                (tzif-transition-time
                                 (vector-ref transitions 0))
                                (tzif-transition-offset first)
                                (tzif-transition-dst? first)))
       (let ((last (vector-ref transitions
                               (- (vector-length transitions) 1))))
         (vector-set! offset-ranges
                      (- (vector-length offset-ranges) 1)
                      (make-entry (tzif-transition-time last)
                                  #f
                                  (tzif-transition-offset last)
                                  (tzif-transition-dst? last))))))
    (do ((i 1 (+ i 1)))
        ((>= i (vector-length transitions)))
      (let ((tzif-entry (vector-ref transitions (- i 1)))
            (tzif-entry-next (vector-ref transitions i)))
        (vector-set! offset-ranges
                     i
                     (make-entry (tzif-transition-time tzif-entry)
                                 (tzif-transition-time tzif-entry-next)
                                 (tzif-transition-offset tzif-entry)
                                 (tzif-transition-dst? tzif-entry)))))
    (set-tzdb-timezone-offset-ranges! old-data offset-ranges)
    (set-tzdb-timezone-tzrule! old-data (get-tzrule footer))))

(define (make-tzdb-timezone zone-name filename)
    (let ((data (%make-tzdb-timezone zone-name #f #f)))
      (update-tzdb-timezone! data filename)
      data))

(define-condition-type &timezone-not-found-condition
  (make-timezone-not-found-condition name)
  timezone-not-found-condition?
  (name timezone-not-found-condition:name))

(define-checked (tz-timezone (name string?))
  ;; Lookup the TZdb "name" in the current known timezone database.
  ;;
  ;; The database is crawled each refresh. Once a filename has been read,
  ;; the filename is cached until the next refresh.
  ;;
  ;; FIXME: This procedure will take the input name as the TZDB name, when
  ;; this might not actually be the case, for example when a user has
  ;; custom timezone files in their /usr/share/zoneinfo folder. Since TZif
  ;; files do not store their TZDB names (only their abbreviated names),
  ;; there is no good way to solve this.
  (accessing-cache
    (lambda ()
      (define value
        (hash-table-ref
         timezone-table
         name
         (lambda ()
           (raise (condition (make-message-condition
                              "Unknown timezone name")
                             (make-who-condition 'tz-timezone)
                             (make-timezone-not-found-condition name)
                             (make-external-error))))))
      (cond
        ((string? value)
         (let ((value (hash-table-ref timezone-table name)))
           (if (string? value)
               (let ((entry (make-tzdb-timezone name value)))
                 (hash-table-set! timezone-table name entry)
                 entry)
               value)))
        ((or (tzdb-timezone? value) (utc-offset-timezone? value))
         value)
        (else (assertion-violation 'tz-timezone
                                   "internal error: invalid timezone"
                                   value))))))

(define (find-system-timezone!)
  ;; NOTE: FreeDesktop specific
  (define (fall-back-to-UTC!)
    (display "Warning: Could not find system timezone. \
Falling back to UTC.\n" (current-error-port))
    (set! system-timezone-variable utc-timezone))
  (define (fall-back-to-Factory!)
    (display "Warning: Could not find system timezone. Trying \
Factory timezone.\n" (current-error-port))
    (hash-table-ref
     timezone-table
     "Factory"
     fall-back-to-UTC!
     (lambda (value)
       (if (string? value)
           (let ((entry (make-tzdb-timezone "Factory" value)))
             (hash-table-set! timezone-table "Factory" entry)
             (set! system-timezone-variable entry))
           (set! system-timezone-variable value)))))
  (define (try-TZ-environment-variable!)
    (let ((env (get-environment-variable "TZ")))
      (cond
        ((and env (hash-table-contains? timezone-table env))
         (set! system-timezone-variable (tz-timezone env)))
        (else (fall-back-to-Factory!)))))
  (define (try-/etc/localtime!)
    (let-values (((linked-to-file name)
                  (discover-/etc/localtime)))
      (cond
        ((not name) (try-TZ-environment-variable!))
        (else
         (set! system-timezone-variable
               (hash-table-ref
                timezone-table
                name
                (lambda ()
                  (make-tzdb-timezone name linked-to-file))
                (lambda (value)
                  (if (string? value)
                      (let* ((entry (make-tzdb-timezone name value)))
                        (hash-table-set! timezone-table name entry)
                        entry)
                      value))))))))
  (try-/etc/localtime!))

(define (reload-timezone-data!)
  (maybe-writing-tzdb
   (lambda ()
     (let ((timezones (discover-tzdb)))
       (hash-table-for-each
        (lambda (timezone-name timezone-path)
          (hash-table-ref
           timezone-table
           timezone-name
           (lambda ()
             (hash-table-set! timezone-table
                              timezone-name
                              timezone-path))
           (lambda (old-data)
             ;; Update path, or update timezone object.
             ;; Do nothing to UTC offset timezones.
             (cond
               ((string? old-data)
                (hash-table-set! timezone-table
                                 timezone-name
                                 timezone-path))
               ((tzdb-timezone? old-data)
                (update-tzdb-timezone! old-data timezone-path))))))
          timezones))
     (set! last-refresh (current-moment))
     (find-system-timezone!))))

(reload-timezone-data!)
