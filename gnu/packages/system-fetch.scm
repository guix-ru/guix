;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2017 Ethan R. Jones <doubleplusgood23@gmail.com>
;;; Copyright © 2017–2019 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2018 Rutger Helling <rhelling@mykolab.com>
;;; Copyright © 2020 Oleg Pykhalov <go.wigust@gmail.com>
;;; Copyright © 2020 Michael Rohleder <mike@rohleder.de>
;;; Copyright © 2020, 2023 Bavier <bavier@posteo.net>
;;; Copyright © 2025 Artyom V. Poptsov <poptsov.artyom@gmail.com>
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
  #:use-module (guix build-system trivial)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages ncurses))

(define-public neofetch
  (package
    (name "neofetch")
    (version "7.1.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/dylanaraps/neofetch")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0i7wpisipwzk0j62pzaigbiq42y1mn4sbraz4my2jlz6ahwf00kv"))))
    (build-system gnu-build-system)
    (arguments
     (list #:tests? #f                      ; there are no tests
           #:make-flags
           #~(list (string-append "PREFIX=" #$output))
           #:phases
           #~(modify-phases %standard-phases
               (delete 'configure))))         ; no configure script
    (home-page "https://github.com/dylanaraps/neofetch")
    (synopsis "System information script")
    (description "Neofetch is a command-line system information tool written in
Bash.  Neofetch displays information about your system next to an image, your OS
logo, or any ASCII file of your choice.  The main purpose of Neofetch is to be
used in screenshots to show other users what operating system or distribution
you are running, what theme or icon set you are using, etc.")
    (license license:expat)))

(define-public ufetch
  (package
    (name "ufetch")
    (version "0.4")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.com/jschx/ufetch.git")
                    (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0858hq9lannyh4ipvrlk3syc576r2x6f6hr08n0hfsn3x3ndzjl9"))))
    (build-system trivial-build-system)
    (inputs
     `(("bash" ,bash)
       ("tput" ,ncurses)))
    (arguments
     `(#:modules ((guix build utils))
       #:builder
       (begin
         (use-modules (guix build utils))
         (let* ((source (assoc-ref %build-inputs "source"))
                (output (assoc-ref %outputs "out"))
                (bindir (string-append output "/bin"))
                (docdir (string-append output "/share/doc/ufetch-" ,version))
                (tput   (search-input-file %build-inputs "/bin/tput")))
           (install-file (string-append source "/LICENSE") docdir)
           (setenv "PATH" (string-append (assoc-ref %build-inputs "bash") "/bin"))
           (mkdir-p bindir)
           (for-each (lambda (src)
                       (let ((dst (string-append bindir "/" (basename src))))
                         (copy-file src dst)
                         (patch-shebang dst)
                         (substitute* dst (("tput") tput))))
                     (find-files source "ufetch-[[:alpha:]]*$"))
           ;; Note: the `ufetch` we create below will only work if run under
           ;; the Guix System.  I.e. a user trying to run `ufetch` on a
           ;; foreign distro will not get great results.  The `screenfetch`
           ;; program does actual runtime detection of the operating system,
           ;; and would be a better choice in such a situation.
           (symlink "ufetch-guix" (string-append bindir "/ufetch"))))))
    (home-page "https://gitlab.com/jschx/ufetch")
    (synopsis "Tiny system info")
    (description "This package provides a tiny system info utility.")
    (license license:expat)))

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
