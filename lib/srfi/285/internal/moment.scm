;;; SPDX-FileCopyrightText: 2024-2026 Arvydas Silanskas
;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

;;; UNIX timestamp.
(define-record-type <moment>
  (make-moment* second nanosecond)
  moment?
  (second moment-second)
  (nanosecond moment-nanosecond))

(define-case-checked moment-add-seconds
  (((moment moment?) (seconds exact-integer?))
   (make-moment* (+ (moment-second moment) seconds)
                 (moment-nanosecond moment)))
  (((moment moment?)
    (seconds exact-integer?)
    (nanoseconds (lambda (x) (and (rational? x) (exact? x)))))
   (let ((new-nanoseconds (+ (moment-nanosecond moment)
                             nanoseconds))
         (seconds (+ (moment-second moment) seconds)))
     (if (negative? new-nanoseconds)
         (do ((nanoseconds nanoseconds (+ nanoseconds #e1e9))
              (seconds seconds (- seconds 1)))
             ((not (negative? nanoseconds))
              (make-moment* seconds nanoseconds)))
         (do ((nanoseconds new-nanoseconds (- nanoseconds #e1e9))
              (seconds seconds (+ seconds 1)))
             ((< nanoseconds #e1e9)
              (make-moment* seconds nanoseconds)))))))

(define-checked (moment-difference (m1 moment?) (m2 moment?))
  (let ((m1-second (moment-second m1))
        (m1-nanosecond (moment-nanosecond m1))
        (m2-second (moment-second m2))
        (m2-nanosecond (moment-nanosecond m2)))
    (normalize-time-components-to-seconds
     (time-delta+ (seconds-delta (- m1-second m2-second))
                  (nanoseconds-delta (- m1-nanosecond m2-nanosecond))))))

(define (make-transitive binary-predicate)
  (lambda (x y . rest)
    (let loop ((x x) (y y) (rest rest))
      (and (binary-predicate x y)
           (or (null? rest)
               (loop y (car rest) (cdr rest)))))))

(define-checked (%moment=? (m1 moment?) (m2 moment?))
  (and (= (moment-second m1) (moment-second m2))
       (= (moment-nanosecond m1) (moment-nanosecond m2))))
(define moment=? (make-transitive %moment=?))

(define-checked (%moment<? (m1 moment?) (m2 moment?))
    (or (< (moment-second m1) (moment-second m2))
        (and (= (moment-second m1) (moment-second m2))
             (< (moment-nanosecond m1) (moment-nanosecond m2)))))
(define moment<? (make-transitive %moment<?))

(define-checked (%moment<=? (m1 moment?) (m2 moment?))
    (or (< (moment-second m1) (moment-second m2))
        (and (= (moment-second m1) (moment-second m2))
             (<= (moment-nanosecond m1) (moment-nanosecond m2)))))
(define moment<=? (make-transitive %moment<=?))

(define-checked (%moment>? (m1 moment?) (m2 moment?))
    (or (> (moment-second m1) (moment-second m2))
        (and (= (moment-second m1) (moment-second m2))
             (> (moment-nanosecond m1) (moment-nanosecond m2)))))
(define moment>? (make-transitive %moment>?))

(define-checked (%moment>=? (m1 moment?) (m2 moment?))
    (or (> (moment-second m1) (moment-second m2))
        (and (= (moment-second m1) (moment-second m2))
             (>= (moment-nanosecond m1) (moment-nanosecond m2)))))
(define moment>=? (make-transitive %moment>=?))
