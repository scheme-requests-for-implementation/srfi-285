;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 internal discover-tzdb)
  (export discover-tzdb discover-/etc/localtime)
  (import (scheme base) (scheme case-lambda) (scheme process-context)
          (srfi 285 internal tzif)
          (srfi 1) (srfi 128))
  (import (srfi 125))
  (cond-expand
    ((library (srfi 170))
     (import (only (srfi 170)
                   file-info
                   file-info-directory?
                   file-info-symlink?
                   read-symlink
                   directory-files))
     (begin
       (define (is-symlink? filename)
         (file-info-symlink? (file-info filename #t)))
       (define (filename-directory? filename)
         (file-info-directory? (file-info filename #t)))))
    (chibi
     (import (rename (only (chibi filesystem)
                           file-directory?
                           directory-files
                           file-link?
                           read-symlink)
                     (file-link? is-symlink?)
                     (read-link read-symlink)
                     (file-directory? filename-directory?))))
    (chicken
     (import (rename (only (chicken file posix)
                           symbolic-link?
                           read-symbolic-link)
                     (symbolic-link? is-symlink?))
             (rename (only (chicken file) directory directory-exists?)
                     (directory directory-files)
                     (directory-exists? filename-directory?)))
     (begin
       (define (read-symlink x)
         (read-symbolic-link x #t))))
    #;(sagittarius    ; Need to be able to resolve symbolic link name
     (import (only (rename (sagittarius)
                           (file-directory? filename-directory?)
                           (file-symbolic-link? is-symlink?)
                           (read-directory directory-files))
                   filename-directory?
                   read-directory)))
    (else (begin (error "need a filesystem interface"))))
  (cond-expand
    ((library (srfi 152))
     (import (only (srfi 152) string-split string-join)))
    ((library (srfi 130))
     (import (only (srfi 130) string-split string-join)))
    ((library (srfi 13))
     (import (only (srfi 13) string-split string-join)))
    (else
     (begin (error "need a string library"))))
  (include "discover-tzdb.scm"))