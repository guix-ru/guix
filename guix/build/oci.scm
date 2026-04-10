;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>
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

(define-module (guix build oci)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (system->oci-architecture
            system->oci-operating-system))

;;; Commentary:
;;;
;;; This is the build-side support code of (guix oci-download) and (guix docker).
;;; It allows an OCI image to be pulled from a registry and stored as a tarball.
;;;
;;; Code:

(define (system->oci-operating-system system)
  "Return the OCI operating system for SYSTEM, a Guix system name such as
\"x86_64-linux\" or a GNU triplet such as \"x86_64-unknown-linux-gnu\"."
  (match (string-split system #\-)
    ((_ "gnu" _ ...) "hurd")
    ((_ "linux" _ ...) "linux")
    ((_ _ "gnu" _ ...) "hurd")
    ((_ _ "linux" _ ...) "linux")
    (_
     (error
      (format #f "Unknown OCI image system: ~a" system)))))

(define (system->oci-architecture system)
  "Return the OCI architecture for SYSTEM, a Guix system name such as
\"x86_64-linux\" or a GNU triplet such as \"x86_64-unknown-linux-gnu\"."
  (match (string-split system #\-)
    (("x86_64" _ ...) "amd64")
    (("aarch64" _ ...) "arm64")
    (((or "arm" "armhf") _ ...) "arm")
    (((or "i586" "i686") _ ...) "386")
    (("mips64" _ ...) "mips64le")
    (("powerpc" _ ...) "ppc")
    (("powerpc64le" _ ...) "ppc64le")
    (("riscv64" _ ...) "riscv64")
    (("s390x" _ ...) "s390x")
    ((architecture _ ...)
     (error
      (format #f "Unknown OCI image architecture: ~a" architecture)))))
