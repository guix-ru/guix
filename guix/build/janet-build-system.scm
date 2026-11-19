;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2026 Igorj Gorjaĉev <igor@goryachev.org>
;;;
;;; This file is part of GNU Guix.
;;;
;;; GNU Guix is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; GNU Guix is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with GNU Guix.  If not, see <http://www.gnu.org/licenses/>.

(define-module (guix build janet-build-system)
  #:use-module ((guix build gnu-build-system) #:prefix gnu:)
  #:use-module (guix build union)
  #:use-module (guix build utils)
  #:use-module (ice-9 match)
  #:export (janet-build
            %standard-phases))

(define (janet-pm . args) (apply invoke "janet-pm" args))

(define* (set-janet-env #:key janet-path janet-build-type #:allow-other-keys
                        #:rest args)
  (setenv "JANET_BUILD_TYPE" janet-build-type)
  (setenv "JANET_PATH" janet-path))

(define* (configure #:key inputs janet-path janet-lib #:allow-other-keys)
  (define (search-input-directories dir)
    (filter directory-exists?
            (map (match-lambda
                   ((name . directory)
                    (string-append directory "/" dir)))
                 inputs)))
  (union-build janet-path
               (search-input-directories janet-lib)
               #:create-all-directories? #t
               #:log-port (%make-void-port "w")))

(define* (build #:key inputs #:allow-other-keys)
  (janet-pm "build"))

(define* (check #:key (tests? #t) #:allow-other-keys)
  (if tests?
      (janet-pm "test")
      (format #t "tests? = ~a~%" tests?)))

(define* (install #:key janet-path janet-lib outputs #:allow-other-keys)
  (define (delete-symlinks path)
    (for-each
     delete-file
     (find-files path
                 (lambda (file stat)
                   (symbolic-link? file)))))
  (define (delete-empty-directories path)
    (let* ((initial
            (find-files path
                        (lambda (file stat)
                          (eq? (stat:type stat)
                               'directory))
                        #:directories? #t))
           (tokenized
            (map
             (lambda (raw-path)
               (string-split raw-path #\/)) initial))
           (sorted-tokenized
            (sort tokenized (lambda (a b) (> (length a) (length b)))))
           (sorted
            (map
             (lambda (tokenized-path)
               (string-join tokenized-path "/")) sorted-tokenized)))
      (for-each
       (lambda (file)
         (false-if-exception (rmdir file)))
       sorted)))
  (let* ((out (assoc-ref outputs "out"))
         (out-lib (string-append out janet-lib)))
    (janet-pm "install")
    (delete-symlinks janet-path)
    (delete-empty-directories janet-path)
    (mkdir-p out-lib)
    (copy-recursively janet-path out-lib)))

(define %standard-phases
  (modify-phases gnu:%standard-phases
    (add-after 'set-paths 'set-janet-env set-janet-env)
    (delete 'bootstrap)
    (delete 'check)
    (replace 'configure configure)
    (replace 'build build)
    (replace 'install install)
    (add-after 'install 'check check)))

(define janet-build gnu:gnu-build)
