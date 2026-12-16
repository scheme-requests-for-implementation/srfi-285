;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define (discover-tzdb! base-directory table)
  (define (discover! directory base)
    (when (filename-directory? directory)
      (for-each (lambda (filename)
                  (when (not (member filename '("." "..")))
                    (let ((path (string-append directory "/" filename)))
                      (cond
                        ((filename-directory? path)
                         (discover! path
                                    (string-append base filename "/")))
                        ((tzif-file? path)
                         (hash-table-intern! table
                                             (string-append base filename)
                                             (lambda () path)))))))
                (directory-files directory))))
  (discover! base-directory ""))

(define (get-tzpath)
  (let* ((dir (get-environment-variable "TZDIR"))
         (path (get-environment-variable "TZPATH"))
         (l (append (if dir
                        (list dir)
                        '())
                    (if path
                        (string-split path ":")
                        '()))))
    (if (null? l)
        '("/usr/share/zoneinfo" "/etc/zoneinfo")
        l)))

(define string-comparator
  (make-comparator string? string=? string<? string-hash))

(define discover-tzdb
  (case-lambda
    (() (discover-tzdb (get-tzpath)))
    ((path-list)
     (let ((table (make-hash-table string-comparator)))
       (for-each (lambda (base-directory)
                   (discover-tzdb! base-directory table))
                 path-list)
        table))))

(define (chop-directory tzpath sub-filename)
  (let* ((sub-filename (string-split sub-filename "/"))
         (sub-filename-len (length sub-filename)))
    (any (lambda (tzpathname)
           (let* ((tzpathlist (string-split tzpathname "/"))
                  (tzpathlist-len (length tzpathlist)))
             (and (<= tzpathlist-len sub-filename-len)
                  (equal? (take sub-filename tzpathlist-len)
                          tzpathlist)
                  (string-join (drop sub-filename tzpathlist-len)
                               "/"))))
         tzpath)))

(define discover-/etc/localtime
  (case-lambda
    (() (discover-/etc/localtime (get-tzpath)))
    ((path-list)
     (if (is-symlink? "/etc/localtime")
         (let ((linked-to-file (read-symlink "/etc/localtime")))
           (values linked-to-file
                   (chop-directory path-list linked-to-file)))
         (values #f #f)))))
