;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2026 Luca Kredel <luca.kredel@web.de>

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

(define-module (gnu packages system-fetch)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system gnu)
  #:use-module (guix git-download)
  #:use-module (guix packages))

(define-public yoctofetch
  (package
    (name "yoctofetch")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://codeberg.org/Phosphenius/yoctofetch.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0smkaydv74p2231gafibvqbwsy469w56hya8gz8wq0gw7m2l7zh3"))))
    ; Support for other platforms not available per upstream:
    ; https://codeberg.org/Phosphenius/yoctofetch#supported-platforms
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (build-system gnu-build-system)
    (arguments
     (list
      #:tests? #f)) ; No tests available.
    (home-page "https://codeberg.org/Phosphenius/yoctofetch")
    (synopsis "Fast and low footprint system fetch tool for the Linux UAPI")
    (description
     "This package provides a system fetch tool, similar to
@command{neofetch}, @command{fastfetch}, etc.  It is lightweight and
has a focus on performance.  It can be used as a greeter by starting
it from @file{~/.bashrc} for example.")
    (properties '((tunable? . #t)))
    (license license:gpl3+)))
