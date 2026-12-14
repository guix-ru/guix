;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2013 Cyril Roelandt <tipecaml@gmail.com>
;;; Copyright © 2014, 2015 Mark H Weaver <mhw@netris.org>
;;; Copyright © 2015 Andreas Enge <andreas@enge.fr>
;;; Copyright © 2015 David Hashe <david.hashe@dhashe.com>
;;; Copyright © 2016 Eric Bavier <bavier@member.fsf.org>
;;; Copyright © 2016 Jan Nieuwenhuizen <janneke@gnu.org>
;;; Copyright © 2016, 2018-2020, 2023, 2024 Efraim Flashner <efraim@flashner.co.il>
;;; Copyright © 2016-2024 Julien Lepiller <julien@lepiller.eu>
;;; Copyright © 2017 Ben Woodcroft <donttrustben@gmail.com>
;;; Copyright © 2017, 2018, 2019, 2020 Tobias Geerinckx-Rice <me@tobias.gr>
;;; Copyright © 2018 Peter Kreye <kreyepr@gmail.com>
;;; Copyright © 2018, 2019 Gabriel Hondet <gabrielhondet@gmail.com>
;;; Copyright © 2018 Kei Kebreau <kkebreau@posteo.net>
;;; Copyright © 2019 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2020 Brett Gilio <brettg@gnu.org>
;;; Copyright © 2020 Marius Bakke <marius@gnu.org>
;;; Copyright © 2020, 2021, 2025 Simon Tournier <zimon.toutoune@gmail.com>
;;; Copyright © 2020 divoplade <d@divoplade.fr>
;;; Copyright © 2020, 2021, 2022 pukkamustard <pukkamustard@posteo.net>
;;; Copyright © 2021 aecepoglu <aecepoglu@fastmail.fm>
;;; Copyright © 2021 Sharlatan Hellseher <sharlatanus@gmail.com>
;;; Copyright © 2021 Xinglu Chen <public@yoctocell.xyz>
;;; Copyright © 2021 Ivan Gankevich <i.gankevich@spbu.ru>
;;; Copyright © 2021 Maxime Devos <maximedevos@telenet.be>
;;; Copyright © 2021 Sarah Morgensen <iskarian@mgsn.dev>
;;; Copyright © 2022 Maxim Cournoyer <maxim@guixotic.coop>
;;; Copyright © 2022 John Kehayias <john.kehayias@protonmail.com>
;;; Copyright © 2022 Garek Dyszel <garekdyszel@disroot.org>
;;; Copyright © 2023 Csepp <raingloom@riseup.net>
;;; Copyright © 2023, 2024 Foundation Devices, Inc. <hello@foundation.xyz>
;;; Copyright © 2023 Arnaud DABY-SEESARAM <ds-ac@nanein.fr>
;;; Copyright © 2024 Sören Tempel <soeren@soeren-tempel.net>
;;; Copyright © 2025 Jussi Timperi <jussi.timperi@iki.fi>
;;; Copyright © 2025 Jason Conroy <jconroy@tscripta.net>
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

(define-module (gnu packages ocaml5)
  #:use-module (gnu packages)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages libevent)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages m4)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages multiprecision)
  #:use-module (gnu packages node)
  #:use-module (gnu packages parallel)
  #:use-module (gnu packages pcre)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages rsync)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages unicode)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages vim)
  #:use-module (gnu packages virtualization)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xorg)
  #:use-module ((guix build-system dune)
                #:select ((ocaml5-dune-build-system . dune-build-system)
                          %dune-build-system-modules))
  #:use-module ((guix build-system ocaml)
                #:select ((ocaml5-build-system . ocaml-build-system)
                          ocaml-native-compiler-available?))
  #:use-module (guix build-system gnu)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix utils))

;; An origin for a Jane Street project hosted on Github.
(define (janestreet-git-origin name version hash-string)
  (origin
    (method git-fetch)
    (uri (git-reference
           (url (string-append
                 "https://github.com/janestreet/" name))
           (commit (string-append "v" version))))
    (file-name (git-file-name name version))
    (sha256
     (base32 hash-string))))

;; WARNING: this older release of the compiler has known vulnerabilities and
;; is NOT supported. It remains in the distribution only to aid in building a
;; bootstrap chain.
;;
;; For example, all versions in the 5.x series < 5.4.1 are vulnerable to
;; CVE-2026-28364:
;; https://github.com/ocaml/security-advisories/blob/main/advisories/2026/OSEC-2026-01.md
(define-public ocaml-5.0
  (package
    (name "ocaml")
    (version "5.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/ocaml/ocaml")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "1p0p8wldrnbr61wfy3x4122017g4k5gjvfwlg3mvlqn8r2fxn2m5"))))
    (build-system gnu-build-system)
    (native-search-paths
     (list (search-path-specification
            (variable "OCAMLPATH")
            (files (list "lib/ocaml" "lib/ocaml/site-lib")))
           (search-path-specification
            (variable "CAML_LD_LIBRARY_PATH")
            (files (list "lib/ocaml/site-lib/stubslibs"
                         "lib/ocaml/site-lib/stublibs")))))
    (native-inputs
     (list parallel perl pkg-config))
    (inputs
     (list libx11 libiberty ;needed for objdump support
           zlib))                       ;also needed for objdump support
    (arguments
     `(#:configure-flags '("--enable-ocamltest")
       #:test-target "tests"
       ;; This doesn't have the desired effect and makes test runs less
       ;; stable. See https://codeberg.org/guix/guix/pulls/2933.
       #:parallel-tests? #f
       #:make-flags '("defaultentry")
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'enable-parallel-tests
           (lambda _
             ;; Patch the `tests` build target to enable a special parallel
             ;; execution mode based on GNU Parallel.
             (substitute* "Makefile"
               (("-C testsuite all") "-C testsuite parallel"))))
         (add-after 'unpack 'patch-/bin/sh-references
           (lambda* (#:key inputs #:allow-other-keys)
             (let* ((sh (search-input-file inputs "/bin/sh"))
                    (quoted-sh (string-append "\"" sh "\"")))
               (with-fluids ((%default-port-encoding #f))
                 (for-each
                  (lambda (file)
                    (substitute* file
                      (("\"/bin/sh\"")
                       (begin
                         (format (current-error-port) "\
patch-/bin/sh-references: ~a: changing `\"/bin/sh\"' to `~a'~%"
                                 file quoted-sh)
                         quoted-sh))))
                  (find-files "." "\\.ml$")))))))))
    (home-page "https://ocaml.org/")
    (synopsis "The OCaml programming language")
    (description
     "OCaml is a general purpose industrial-strength programming language with
an emphasis on expressiveness and safety.  Developed for more than 20 years at
Inria it benefits from one of the most advanced type systems and supports
functional, imperative and object-oriented styles of programming.")
    ;; The compiler is distributed under qpl1.0 with a change to choice of
    ;; law: the license is governed by the laws of France.  The library is
    ;; distributed under lgpl2.0.
    (license (list license:qpl license:lgpl2.0))))

(define-public ocaml-5.4
  (package
    (inherit ocaml-5.0)
    (version "5.4.1")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/ocaml/ocaml")
                    (commit version)))
              (file-name (git-file-name "ocaml" version))
              (sha256
               (base32
                "0bpfwdfc7j53hb57arb6nxdj0ahkcxzkbj2ax90nvkjcyr96xcr3"))))))

;; The default ocaml 5.x compiler, for those packages that depend on a
;; compiler explicitly.
(define-public ocaml ocaml-5.4)

(define-public ocamlbuild
  (package
    (name "ocaml5-ocamlbuild")
    (version "0.16.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/ocamlbuild")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "148r0imzsalr7c3zqncrl4ji29wpb5ls5zkqxy6xnh9q99gxb4a6"))))
    (build-system ocaml-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list (string-append "OCAMLBUILD_PREFIX="
                             #$output)
              (string-append "OCAMLBUILD_BINDIR="
                             #$output "/bin")
              (string-append "OCAMLBUILD_LIBDIR="
                             #$output "/lib/ocaml/site-lib")
              (string-append "OCAMLBUILD_MANDIR="
                             #$output "/share/man")
              (string-append "OCAML_NATIVE="
                             (if #$(ocaml-native-compiler-available?) "true"
                                 "false")))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'configure
            (lambda* (#:key configure-flags #:allow-other-keys)
              (apply invoke "make" "configure" configure-flags))))
      ;; some failures because of changes in OCaml's error message formatting
      #:tests? #f))
    (native-inputs (list ocaml))
    (home-page "https://github.com/ocaml/ocamlbuild")
    (synopsis "OCaml build tool")
    (description "OCamlbuild is a generic build tool, that has built-in rules
for building OCaml library and programs.")
    (license license:lgpl2.1+)))

(define-public ocaml-opam-file-format
  (package
    (name "ocaml5-opam-file-format")
    (version "2.1.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/opam-file-format")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dmnb1mqdy4913f9ma446hi5m99q7hfibj6j0m8x2wsfnfy2fw62"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f ;No tests
       #:make-flags ,#~(list (string-append "LIBDIR="
                                            #$output "/lib/ocaml/site-lib"))
       #:phases (modify-phases %standard-phases
                  (delete 'configure))))
    (home-page "https://opam.ocaml.org")
    (synopsis "Parser and printer for the opam file syntax")
    (description "This package contains a parser and a pretty-printer for
the opam file format.")
    ;; With static-linking exception
    (license license:lgpl2.1+)))

(define-public ocaml5.4-result
  (package
    (name "ocaml5.4-result")
    (version "1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/janestreet/result")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "166laj8qk7466sdl037c6cjs4ac571hglw4l5qpyll6df07h6a7q"))))
    (build-system dune-build-system)
    (arguments
     `(#:dune ,ocaml5.4-dune-bootstrap))
    (home-page "https://github.com/janestreet/result")
    (synopsis "Compatibility Result module")
    (description
     "Uses the new result type defined in OCaml >= 4.03 while
staying compatible with older version of OCaml should use the Result module
defined in this library.")
    (license license:bsd-3)))

(define-public ocaml5.0-result
  (package
    (inherit ocaml5.4-result)
    (name "ocaml5.0-result")
    (arguments
     `(#:dune ,ocaml5.0-dune-bootstrap
       #:ocaml ,ocaml-5.0
       #:findlib ,ocaml5.0-findlib))))

;; Use this version of `ocaml-result` for packages built with the default
;; ocaml 5.x compiler.
(define-public ocaml-result ocaml5.4-result)

(define-public ocaml-topkg
  (package
    (name "ocaml5-topkg")
    (version "1.0.6")
    (source (origin
              (method url-fetch)
              (uri (string-append "http://erratique.ch/software/topkg/releases/"
                                  "topkg-" version ".tbz"))
              (sha256
               (base32
                "11ycfk0prqvifm9jca2308gw8a6cjb1hqlgfslbji2cqpan09kpq"))))
    (build-system ocaml-build-system)
    (native-inputs
     (list ocamlbuild opam-installer))
    (propagated-inputs (list ocaml-result))
    (arguments
     `(#:tests? #f
       #:build-flags '("build")
       #:phases
       ,#~(modify-phases %standard-phases
            (delete 'configure))))
    (home-page "https://erratique.ch/software/topkg")
    (synopsis "Transitory OCaml software packager")
    (description "Topkg is a packager for distributing OCaml software.  It
provides an API to describe the files a package installs in a given build
configuration and to specify information about the package's distribution,
creation and publication procedures.")
    (license license:isc)))

(define-public ocaml-seq
  (package
    (name "ocaml5-seq")
    (version "0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/c-cube/seq")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1cjpsc7q76yfgq9iyvswxgic4kfq2vcqdlmxjdjgd4lx87zvcwrv"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:phases
       (modify-phases %standard-phases
         (delete 'configure)
         (delete 'build)
         (replace 'install
           (lambda* (#:key outputs #:allow-other-keys)
             (let ((install-dir (string-append (assoc-ref outputs "out")
                                               "/lib/ocaml/site-lib/seq")))
               (mkdir-p install-dir)
               (with-output-to-file (string-append install-dir "/META")
                 (lambda _
                   (display "name=\"seq\"
version=\"[distributed with ocaml]\"
description=\"dummy package for compatibility\"
requires=\"\"")))
               #t))))))
    (home-page "https://github.com/c-cube/seq")
    (synopsis "OCaml's standard iterator type")
    (description "This package is a compatibility package for OCaml's
standard iterator type starting from 4.07.")
    (license license:lgpl2.1+)))

(define-public ocaml-stdlib-shims
  (package
    (name "ocaml5-stdlib-shims")
    (version "0.3.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/ocaml/stdlib-shims")
                     (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0gmg8w67j3ww17llk7hl4dx0vq7p50rn5s4ib9sy984k543rz59h"))))
    (build-system dune-build-system)
    (home-page "https://github.com/ocaml/stdlib-shims")
    (synopsis "OCaml stdlib features backport to older OCaml compilers")
    (description "This package backports some of the new stdlib features to
older compilers, such as the Stdlib module.  This allows projects that require
compatibility with older compiler to use these new features in their code.")
    ;; with ocaml-linking exception
    (license license:lgpl2.1+)))

(define-public ocaml-either
  (package
    (name "ocaml5-either")
    (version "1.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/either")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "099p1m24vz5i0043zcfp88krzjsa2qbrphrm4bnx84gif5vgkxwm"))))
    (build-system dune-build-system)
    (home-page "https://github.com/mirage/either")
    (synopsis
     "Either module for backward compatibility with older Stdlib versions")
    (description "This library is a compatibility module for the Either module
introduced in Stdlib with OCaml 4.12.0.")
    (license license:expat)))

(define-public ocaml-cmdliner
  (package
    (name "ocaml5-cmdliner")
    (version "1.3.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://erratique.ch/software/cmdliner/releases/"
                           "cmdliner-" version ".tbz"))
       (sha256
        (base32 "1fwc2rj6xfyihhkx4cn7zs227a74rardl262m2kzch5lfgsq10cf"))))
    (build-system dune-build-system)
    (inputs (list ocaml-result))
    (arguments
     `(#:tests? #f))
    (home-page "https://erratique.ch/software/cmdliner")
    (synopsis "Declarative definition of command line interfaces for OCaml")
    (description
     "Cmdliner is a module for the declarative definition of command
line interfaces.  It provides a simple and compositional mechanism to convert
command line arguments to OCaml values and pass them to your functions.  The
module automatically handles syntax errors, help messages and UNIX man page
generation.  It supports programs with single or multiple commands and respects
most of the POSIX and GNU conventions.")
    (license license:bsd-3)))

(define-public ocaml-cppo
  (package
    (name "ocaml5-cppo")
    (version "1.6.9")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mjambon/cppo")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1c8jlr2s0allw1h6czz5q24vn5jsnrrh44j7hjyilzaifm17dlrm"))))
    (build-system dune-build-system)
    (arguments
     `(#:tests? #f))
    (native-inputs (list ocamlbuild))
    (home-page "https://github.com/mjambon/cppo")
    (synopsis "Equivalent of the C preprocessor for OCaml programs")
    (description
     "Cppo is an equivalent of the C preprocessor for OCaml
programs.  It allows the definition of simple macros and file inclusion.  Cppo is:
@enumerate
@item more OCaml-friendly than @command{cpp}
@item easy to learn without consulting a manual
@item reasonably fast
@item simple to install and to maintain.
@end enumerate")
    (license license:bsd-3)))

(define-public ocaml-bigarray-compat
  (package
    (name "ocaml5-bigarray-compat")
    (version "1.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/bigarray-compat")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0hif5baiwswdblymyfbxh9066pfqynlz5vj3b2brpn0a12k6i5fq"))))
    (build-system dune-build-system)
    (arguments
     `(#:tests? #f)) ;no tests
    (home-page "https://github.com/mirage/bigarray-compat")
    (synopsis "OCaml compatibility library")
    (description "This package contains a compatibility library for
@code{Stdlib.Bigarray} in OCaml.")
    (license license:isc)))

(define-public ocaml-mmap
  (package
    (name "ocaml5-mmap")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mmap")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a7w7l682cbksn2zlmz24gb519x7wb65ivr5vndm9x5pi9fw5pfb"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-bigarray-compat))
    (home-page "https://github.com/mirage/mmap")
    (synopsis "File mapping for OCaml")
    (description
     "This project provides a @command{Mmap.map_file} function
for mapping files in memory.  This function is the same as the
@command{Unix.map_file} function added in OCaml >= 4.06.")
    (license (list license:qpl license:lgpl2.0))))

(define-public ocaml-astring
  (package
    (name "ocaml5-astring")
    (version "0.8.5")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "http://erratique.ch/software/astring/releases/astring-" version
             ".tbz"))
       (sha256
        (base32 "1ykhg9gd3iy7zsgyiy2p9b1wkpqg9irw5pvcqs3sphq71iir4ml6"))))
    (build-system ocaml-build-system)
    (native-inputs (list ocamlbuild ocaml-topkg opam-installer))
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (home-page "https://erratique.ch/software/astring")
    (synopsis "Alternative String module for OCaml")
    (description
     "Astring exposes an alternative String module for OCaml.  This
module balances minimality and expressiveness for basic, index-free, string
processing and provides types and functions for substrings, string sets and
string maps.  The String module exposed by Astring has exception safe functions,
removes deprecated and rarely used functions, alters some signatures and names,
adds a few missing functions and fully exploits OCaml's newfound string
immutability.")
    (license license:isc)))

(define-public ocaml-uuidm
  (package
    (name "ocaml5-uuidm")
    (version "0.9.8")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/uuidm/"
                           "releases/uuidm-" version ".tbz"))
       (sha256
        (base32 "1cr6xlzla9fmd587lfhzac0icifspjnqi9f4cdafshj3jn85nrpw"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:build-flags (list "build" "--tests" "true" "--with-cmdliner" "true")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (native-inputs (list ocamlbuild opam-installer))
    (propagated-inputs (list ocaml-cmdliner ocaml-topkg))
    (home-page "https://erratique.ch/software/uuidm")
    (synopsis "Universally unique identifiers for OCaml")
    (description
     "Uuidm is an OCaml module implementing 128 bits universally
unique identifiers (UUIDs) version 3, 5 (named based with MD5, SHA-1 hashing)
and 4 (random based) according to RFC 4122.")
    (license license:isc)))

(define-public ocaml-uutf
  (package
    (name "ocaml5-uutf")
    (version "1.0.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/uutf/releases/"
                           "uutf-" version ".tbz"))
       (sha256
        (base32 "0s05r8ggp1g97zq4rnvbxzj22pv8ld0k5wsdw662jw0y7mhsawl7"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (native-inputs (list ocamlbuild ocaml-topkg opam-installer))
    (propagated-inputs (list ocaml-cmdliner))
    (home-page "https://erratique.ch/software/uutf")
    (synopsis "Non-blocking streaming Unicode codec for OCaml")
    (description
     "Uutf is a non-blocking streaming codec to decode and encode
the UTF-8, UTF-16, UTF-16LE and UTF-16BE encoding schemes.  It can efficiently
work character by character without blocking on IO.  Decoders perform character
position tracking and support newline normalization.

Functions are also provided to fold over the characters of UTF encoded OCaml
string values and to directly encode characters in OCaml Buffer.t values.")
    (license license:isc)))

(define-public ocaml-fmt
  (package
    (name "ocaml5-fmt")
    (version "0.9.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/fmt/releases/fmt-"
                           version ".tbz"))
       (sha256
        (base32 "0q8j2in2473xh7k4hfgnppv9qy77f2ih89yp6yhpbp92ba021yzi"))))
    (build-system ocaml-build-system)
    (native-inputs (list ocamlbuild ocaml-topkg opam-installer))
    (propagated-inputs (list ocaml-cmdliner ocaml-stdlib-shims))
    (arguments
     `(#:tests? #f
       #:build-flags (list "build" "--with-base-unix" "true" "--with-cmdliner"
                           "true")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (home-page "https://erratique.ch/software/fmt")
    (synopsis "OCaml Format pretty-printer combinators")
    (description "Fmt exposes combinators to devise Format pretty-printing
functions.")
    (license license:isc)))

(define-public ocaml-uchar
  (package
    (name "ocaml5-uchar")
    (version "0.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/ocaml/uchar/releases/download/v" version
             "/uchar-" version ".tbz"))
       (sha256
        (base32 "1w2saw7zanf9m9ffvz2lvcxvlm118pws2x1wym526xmydhqpyfa7"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:build-flags (list "native=true" "native-dynlink=true")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (native-inputs (list ocamlbuild opam-installer))
    (home-page "https://github.com/ocaml/uchar")
    (synopsis "Compatibility library for OCaml's Uchar module")
    (description "The uchar package provides a compatibility library for the
`Uchar` module introduced in OCaml 4.03.")
    (license license:lgpl2.1)))

(define-public ocaml-ohex
  (package
    (name "ocaml5-ohex")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://git.robur.coop/robur/ohex")
             (commit (string-append "v" version))))
       (sha256
        (base32 "1ky2vg25h18wjzjb40bm8qyv153wcgh9526xjdrp3f0m14h3yn7n"))
       (file-name (git-file-name name version))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-alcotest))
    (home-page "https://git.robur.coop/robur/ohex")
    (synopsis "Hexadecimal encoding and decoding")
    (description
     "This package provides functionality to decode and encode strings into
hexadecimal representation.")
    (license license:bsd-2)))

(define-public ocaml-mtime
  (package
    (name "ocaml5-mtime")
    (version "2.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://erratique.ch/software/mtime/releases/"
                           "mtime-" version ".tbz"))
       (sha256
        (base32 "1ss4w3qxsfp51d88r0j7dzqs05dbb1xdx11hn1jl9cvd03ma0g9z"))))
    (build-system ocaml-build-system)
    (native-inputs (list ocamlbuild opam-installer))
    (propagated-inputs (list ocaml-topkg))
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (home-page "https://erratique.ch/software/mtime")
    (synopsis "Monotonic wall-clock time for OCaml")
    (description
     "Access monotonic wall-clock time.  It measures time
spans without being subject to operating system calendar time adjustments.")
    (license license:isc)))

(define-public ocaml-ptime
  (package
    (name "ocaml5-ptime")
    (version "1.2.0")
    (source
     (origin
       (method url-fetch)
       (uri "https://erratique.ch/software/ptime/releases/ptime-1.2.0.tbz")
       (sha256
        (base32 "1c1swx6h794gcck358nqfzshlfhyw1zb5ji4h1pc63j9vxzp85ln"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:build-flags (list "build" "--tests" "true")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (propagated-inputs (list ocaml-result))
    (native-inputs (list ocamlbuild ocaml-topkg opam-installer))
    (home-page "https://erratique.ch/software/ptime")
    (synopsis "POSIX time for OCaml")
    (description
     "Ptime offers platform independent POSIX time support in pure OCaml.  It
provides a type to represent a well-defined range of POSIX timestamps with
picosecond precision, conversion with date-time values, conversion with RFC
3339 timestamps and pretty printing to a human-readable, locale-independent
representation.")
    (license license:isc)))

(define-public ocaml-rresult
  (package
    (name "ocaml5-rresult")
    (version "0.7.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/rresult/releases/"
                           "rresult-" version ".tbz"))
       (sha256
        (base32 "0h2mjyzhay1p4k7n0mzaa7hlc7875kiy6m1i3r1n03j6hddpzahi"))))
    (build-system ocaml-build-system)
    (native-inputs (list ocamlbuild opam-installer))
    (propagated-inputs (list ocaml-topkg))
    (arguments
     `(#:tests? #f
       #:build-flags '("build")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (home-page "https://erratique.ch/software/rresult")
    (synopsis "Result value combinators for OCaml")
    (description
     "Handle computation results and errors in an explicit and
declarative manner, without resorting to exceptions.  It defines combinators
to operate on the result type available from OCaml 4.03 in the standard
library.")
    (license license:isc)))

(define-public ocaml-fpath
  (package
    (name "ocaml5-fpath")
    (version "0.7.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/fpath/releases/"
                           "fpath-" version ".tbz"))
       (sha256
        (base32 "03z7mj0sqdz465rc4drj1gr88l9q3nfs374yssvdjdyhjbqqzc0j"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (native-inputs (list ocamlbuild opam-installer))
    (propagated-inputs (list ocaml-topkg ocaml-astring))
    (home-page "https://erratique.ch/software/fpath")
    (synopsis "File system paths for OCaml")
    (description
     "Fpath is an OCaml module for handling file system paths with
POSIX or Windows conventions.  Fpath processes paths without accessing the
file system and is independent from any system library.")
    (license license:isc)))

(define-public ocaml-logs
  (package
    (name "ocaml5-logs")
    (version "0.7.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/logs/releases/"
                           "logs-" version ".tbz"))
       (sha256
        (base32 "1jnmd675wmsmdwyb5mx5b0ac66g4c6gpv5s4mrx2j6pb0wla1x46"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:build-flags (list "build" "--with-js_of_ocaml" "false")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (native-inputs (list ocamlbuild opam-installer))
    (propagated-inputs (list ocaml-fmt
                             ocaml-lwt
                             ocaml-mtime
                             ocaml-result
                             ocaml-cmdliner
                             ocaml-topkg))
    (home-page "https://erratique.ch/software/logs")
    (synopsis "Logging infrastructure for OCaml")
    (description
     "Logs provides a logging infrastructure for OCaml.  Logging is
performed on sources whose reporting level can be set independently.  Log
message report is decoupled from logging and is handled by a reporter.")
    (license license:isc)))

(define-public ocaml-bos
  (package
    (name "ocaml5-bos")
    (version "0.2.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/bos/releases/" "bos-"
                           version ".tbz"))
       (sha256
        (base32 "0dwg7lpaq30rvwc5z1gij36fn9xavvpah1bj8ph9gmhhddw2xmnq"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (native-inputs (list ocamlbuild opam-installer))
    (propagated-inputs (list ocaml-topkg
                             ocaml-astring
                             ocaml-fmt
                             ocaml-fpath
                             ocaml-logs
                             ocaml-rresult))
    (home-page "https://erratique.ch/software/bos")
    (synopsis "Basic OS interaction for OCaml")
    (description
     "Bos provides support for basic and robust interaction with
the operating system in OCaml.  It has functions to access the process
environment, parse command line arguments, interact with the file system and
run command line programs.")
    (license license:isc)))

(define-public ocaml-jsonm
  (package
    (name "ocaml5-jsonm")
    (version "1.0.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/jsonm/releases/"
                           "jsonm-" version ".tbz"))
       (sha256
        (base32 "1mkvi88vwn4rxa5ir3k5qhm8h8z15iyd5rp1ycfj0ls0xfgj6aga"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases ,#~(modify-phases %standard-phases
                     (delete 'configure))))
    (native-inputs (list ocamlbuild ocaml-topkg opam-installer))
    (propagated-inputs (list ocaml-uutf ocaml-cmdliner))
    (home-page "https://erratique.ch/software/jsonm")
    (synopsis "Non-blocking streaming JSON codec for OCaml")
    (description
     "Jsonm is a non-blocking streaming codec to decode and encode
the JSON data format.  It can process JSON text without blocking on IO and
without a complete in-memory representation of the data.")
    (license license:isc)))

(define-public ocaml-xmlm
  (package
    (name "ocaml5-xmlm")
    (version "1.4.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "http://erratique.ch/software/xmlm/releases/"
                           "xmlm-" version ".tbz"))
       (sha256
        (base32 "1ynrjba3wm3axscvggrfijfgsznmphhxnkffqch67l9xiqjm44h9"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases (modify-phases %standard-phases
                  (delete 'configure))))
    (native-inputs (list ocamlbuild ocaml-topkg opam-installer))
    (home-page "https://erratique.ch/software/xmlm")
    (synopsis "Streaming XML codec for OCaml")
    (description
     "Xmlm is a streaming codec to decode and encode the XML data
format.  It can process XML documents without a complete in-memory
representation of the data.")
    (license license:isc)))

(define-public ocaml-react
  (package
    (name "ocaml5-react")
    (version "1.2.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "http://erratique.ch/software/react/releases/react-" version
             ".tbz"))
       (sha256
        (base32 "16cg4byj8lfbbw96dhh8sks5y9n1c3fshz7f2p8m7wgisqax7bf4"))))
    (build-system ocaml-build-system)
    (native-inputs (list ocamlbuild opam-installer ocaml-topkg))
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases (modify-phases %standard-phases
                  (delete 'configure))))
    (home-page "https://erratique.ch/software/react")
    (synopsis "Declarative events and signals for OCaml")
    (description
     "React is an OCaml module for functional reactive programming
(FRP).  It provides support to program with time varying values: declarative
events and signals.  React doesn't define any primitive event or signal, it
lets the client choose the concrete timeline.")
    (license license:bsd-3)))

(define-public ocaml-uunf
  (package
    (name "ocaml5-uunf")
    (version "17.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://erratique.ch/software/uunf/releases/uunf-"
             version ".tbz"))
       (sha256
        (base32 "0q6l33146kymq7nqvx8ck6zpw4y2w8rcff1d1fi6dcv8qi9ijxp5"))))
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f
       #:build-flags (list "build")
       #:phases (modify-phases %standard-phases
                  (delete 'configure))))
    (native-inputs (list ocamlbuild opam-installer ocaml-topkg))
    (propagated-inputs (list ocaml-uutf))
    (home-page "https://erratique.ch/software/uunf")
    (synopsis "Unicode text normalization for OCaml")
    (description
     "Uunf is an OCaml library for normalizing Unicode text.  It supports all
Unicode normalization forms.  The library is independent from any
IO mechanism or Unicode text data structure and it can process text
without a complete in-memory representation.")
    (license license:isc)))

(define-public ocaml-uucd
  (package
    (name "ocaml5-uucd")
    (version "17.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://erratique.ch/software/uucd/releases/"
                           "uucd-" version ".tbz"))
       (sha256
        (base32 "0b98phs4i4p6fyj9pmsbqb2yf62wz1js0pnibcwaqbky8c2w9y49"))))
    (build-system ocaml-build-system)
    (arguments
     '(#:build-flags '("build" "--tests" "true")
       #:phases (modify-phases %standard-phases
                  (delete 'configure))))
    (propagated-inputs (list ocaml-xmlm))
    (native-inputs (list opam-installer ocamlbuild ocaml-topkg))
    (home-page "https://erratique.ch/software/uucd")
    (synopsis "Unicode character database decoder for OCaml")
    (description
     "Uucd is an OCaml module to decode the data of the Unicode
character database from its XML representation.  It provides high-level (but
not necessarily efficient) access to the data so that efficient
representations can be extracted.")
    (license license:isc)))

(define-public ocaml-uucp
  (package
    (name "ocaml5-uucp")
    (version "17.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://erratique.ch/software/uucp/releases/"
                           "uucp-" version ".tbz"))
       (sha256
        (base32 "06xs0ig337vq5a4apyws2qjjj4gwgr1bg1c5lmwssq83gr72s94r"))))
    (build-system ocaml-build-system)
    (arguments
     '(#:build-flags '("build" "--tests" "true")
       #:phases (modify-phases %standard-phases
                  (delete 'configure))))
    (native-inputs (list opam-installer
                         ocamlbuild
                         ocaml-topkg
                         ocaml-uucd
                         ocaml-uunf
                         ocaml-uutf))
    (home-page "https://erratique.ch/software/uucp")
    (synopsis "Unicode character properties for OCaml")
    (description
     "Uucp is an OCaml library providing efficient access to a
selection of character properties of the Unicode character database.")
    (license license:isc)))

(define-public ocaml-uuseg
  (package
    (name "ocaml5-uuseg")
    (version "17.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://erratique.ch/software/uuseg/releases/"
                           "uuseg-" version ".tbz"))
       (sha256
        (base32 "13jc7avvkg9ryvm2w58nz7pvbbggn8xgn0xr5kvwnv0565m3azhn"))))
    (build-system ocaml-build-system)
    (arguments
     '(#:build-flags '("build" "--tests" "true")
       #:phases (modify-phases %standard-phases
                  (delete 'configure))))
    (propagated-inputs (list ocaml-uucp ocaml-uutf ocaml-cmdliner))
    (native-inputs (list opam-installer ocamlbuild ocaml-topkg))
    (home-page "https://erratique.ch/software/uuseg")
    (synopsis "Unicode text segmentation for OCaml")
    (description
     "Uuseg is an OCaml library for segmenting Unicode text.  It
implements the locale-independent Unicode text segmentation algorithms to
detect grapheme cluster, word, and sentence boundaries.  It also uses the
Unicode line breaking algorithm to detect line break opportunities.

The library is independent from any IO mechanism or Unicode text data
structure, and it can process text without a complete in-memory
representation.")
    (license license:isc)))

(define-public ocaml-easy-format
  (package
    (name "ocaml5-easy-format")
    (version "1.3.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mjambon/easy-format")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xap6az4yyb60vb1jfs640wl3cf4njv78p538x9ihhf9f6ij3nh8"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "easy-format"
       #:phases (modify-phases %standard-phases
                  (add-before 'build 'make-writable
                    (lambda _
                      (for-each (lambda (file)
                                  (chmod file #o644))
                                (find-files "." ".")))))))
    (home-page "https://github.com/mjambon/easy-format")
    (synopsis "Interface to the Format module")
    (description "Easy-format is a high-level and functional interface to the
Format module of the OCaml standard library.")
    (license license:bsd-3)))

(define-public ocaml-ocplib-endian
  (package
    (name "ocaml5-ocplib-endian")
    (version "1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/OCamlPro/ocplib-endian/")
             (commit version)))
       (sha256
        (base32 "1klj4g451s7m5r8bxmwc1rpvngpqdm40csnx9smgc06pwy2fax2c"))
       (file-name (git-file-name name version))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-cppo))
    (home-page "https://github.com/OCamlPro/ocplib-endian")
    (synopsis "Optimised functions to read and write int16/32/64 from strings
and bigarrays")
    (description
     "Optimised functions to read and write int16/32/64 from strings
and bigarrays, based on new primitives added in version 4.01.  It works on
strings, bytes and bigstring (Bigarrys of chars), and provides submodules for
big- and little-endian, with their unsafe counter-parts.")
    (license license:lgpl2.1)))

(define-public ocaml-lwt
  (package
    (name "ocaml5-lwt")
    (version "5.6.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocsigen/lwt")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0cfmhw4nsnwba49p06l9fbnbcq75w9fd3kvrr615ihjc9frlmjsy"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "lwt"))
    (native-inputs (list ocaml-cppo pkg-config))
    (inputs (list glib))
    (propagated-inputs (list ocaml-mmap ocaml-ocplib-endian ocaml-result
                             ocaml-seq libev))
    (home-page "https://github.com/ocsigen/lwt")
    (synopsis "Cooperative threads and I/O in monadic style")
    (description
     "Lwt provides typed, composable cooperative threads.  These
make it easy to run normally-blocking I/O operations concurrently in a single
process.  Also, in many cases, Lwt threads can interact without the need for
locks or other synchronization primitives.")
    (license license:lgpl2.1)))

(define-public ocaml-async-kernel
  (package
    (name "ocaml5-async-kernel")
    (version "0.17.0")
    (source
     (janestreet-git-origin "async_kernel" version
      "1zlpppywmzwvszgdc077fgsplv3b6vx0nbrnm70pj94f8znfhikw"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-core ocaml-core-kernel ocaml-ppx-jane))
    (properties `((upstream-name . "async_kernel")))
    (home-page "https://github.com/janestreet/async_kernel")
    (synopsis "Monadic concurrency library")
    (description
     "Contains @code{Async}'s core data structures, like
@code{Deferred}.  @code{Async_kernel} is portable, and so can be used in
JavaScript using @code{Async_js}.")
    (license license:expat)))

(define-public ocaml-async-rpc-kernel
  (package
    (name "ocaml5-async-rpc-kernel")
    (version "0.17.0")
    (source
     (janestreet-git-origin "async_rpc_kernel" version
      "0w7qmf7sp0cnylx76s9x2zri8d2j66l253bqym96igcv1i3acand"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-async-kernel ocaml-core ocaml-ppx-jane
                             ocaml-protocol-version-header))
    (properties `((upstream-name . "async_rpc_kernel")))
    (home-page "https://github.com/janestreet/async_rpc_kernel")
    (synopsis "Platform-independent core of Async RPC library")
    (description
     "Library for building RPC-style protocols.  This library is the portable
part of the Unix-oriented Async_rpc library, and is actively used in
JavaScript.")
    (license license:expat)))

(define-public ocaml-async-unix
  (package
    (name "ocaml5-async-unix")
    (version "0.17.0")
    (source
     (janestreet-git-origin "async_unix" version
      "1905v8bpwr6dqyawky71ia5x31sj8qxx4yn69i6gnyyd17j5w3bw"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-async-kernel
                             ocaml-core
                             ocaml-cstruct
                             ocaml-core-kernel
                             ocaml-core-unix
                             ocaml-ppx-jane))
    (properties `((upstream-name . "async_unix")))
    (home-page "https://github.com/janestreet/async_unix")
    (synopsis "Unix-specific APIs for Async")
    (description
     "Unix-related dependencies for things like system calls and
threads.  System calls that block are delegated to a thread pool managed by
Async_kernel.")
    (license license:expat)))

(define-public ocaml-async-log
  (package
    (name "ocaml5-async-log")
    (version "0.17.0")
    (source
     (janestreet-git-origin "async_log" version
      "0l76v6mffny7s2hwd4gs275a3iawsv9arjs0vhmqm7xlh3g85rax"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-async-kernel
                             ocaml-async-unix
                             ocaml-core
                             ocaml-core-kernel
                             ocaml-ppx-jane
                             ocaml-timezone))
    (properties `((upstream-name . "async_log")))
    (home-page "https://github.com/janestreet/async_log")
    (synopsis "Logging library built on top of Async_unix")
    (description
     "This library provides logging via Async_unix for multiple payload types,
including structured messages.")
    (license license:expat)))

(define-public ocaml-async
  (package
    (name "ocaml5-async")
    (version "0.17.0")
    (source
     (janestreet-git-origin "async" version
      "058lxypv3c9nsqaminrbahkx5axwb43kfrnplrm74r25kcgly10b"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-async-kernel
                             ocaml-async-log
                             ocaml-async-rpc-kernel
                             ocaml-async-unix
                             ocaml-core
                             ocaml-core-kernel
                             ocaml-core-unix
                             ocaml-ppx-jane
                             ocaml-ppx-log
                             ocaml-textutils))
    ;; Test dependency "netkit_sockets" is unknown.
    (arguments
     '(#:tests? #f))
    (home-page "https://github.com/janestreet/async")
    (synopsis "Asynchronous execution library")
    (description
     "Library for asynchronous programming, i.e., programming where some part
of the program must wait for things that happen at times determined by some
external entity (like a human or another program).")
    (license license:expat)))

(define-public ocaml-ounit2
  (package
    (name "ocaml5-ounit2")
    (version "2.2.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/gildor478/ounit.git")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "142vdamq3000fpqr0wjm2dsqhpmhn1zqhj5rf8c9bf7la413smp2"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-seq ocaml-stdlib-shims ocaml-lwt))
    (home-page "https://github.com/gildor478/ounit")
    (synopsis "Unit testing framework for OCaml")
    (description "OUnit2 is a unit testing framework for OCaml.  It is similar
to JUnit and other XUnit testing frameworks.")
    (license license:expat)))

(define-public ocaml-ounit
  (package
    (inherit ocaml-ounit2)
    (name "ocaml5-ounit")
    (arguments
     (list
      #:phases
      ;; Work around an ocamlfind error on bytecode-only architectures by
      ;; installing the package content (a single file) directly.
      #~(modify-phases %standard-phases
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let ((out (assoc-ref outputs "out")))
                (install-file "src/lib/oUnit/META"
                              (string-append
                               out "/lib/ocaml/site-lib/oUnit"))))))))
    (propagated-inputs (list ocaml-ounit2))
    (synopsis "Compatibility shim for ounit2 package")
    (description "This package provides a compatibility shim for ounit2, a unit testing framework
for OCaml.  It is needed only for dependent packages that refer to the library
by its legacy name, oUnit.")
))

(define-public camlzip
  (package
    (name "ocaml5-camlzip")
    (version "1.14")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://github.com/xavierleroy/camlzip")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0k1ldils85lqxzjav610ahsqvsrrxzyki0aja2xpjpw789nw08mx"))))
    (build-system ocaml-build-system)
    (propagated-inputs (list zlib))
    (arguments
     `(#:phases (modify-phases %standard-phases
                  (delete 'configure))
       #:install-target "install-findlib"
       #:make-flags
       ,#~(list "all"
                (string-append "INSTALLDIR=" #$output "/lib/ocaml"))))
    (home-page "https://github.com/xavierleroy/camlzip")
    (synopsis "Provides easy access to compressed files")
    (description "This Objective Caml library provides easy access to
compressed files in ZIP, GZIP and JAR format.  It provides functions for
reading from and writing to compressed files in these formats.")
    ;; With static-linking exception
    (license license:lgpl2.1+)))

(define-public ocaml-crowbar
  (package
    (name "ocaml5-crowbar")
    (version "0.2.1")
    (home-page "https://github.com/stedolan/crowbar")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11f3kiw58g8njx15akx16xcplzvzdw9y6c4jpyfxylkxws4g0f6j"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-ocplib-endian ocaml-cmdliner
                             ocaml-afl-persistent))
    (native-inputs (list ocaml-calendar
                         ocaml-fpath
                         ocaml-uucp
                         ocaml-uunf
                         ocaml-uutf
                         ocaml-pprint))
    (synopsis "QuickCheck-style property testing via afl-fuzz")
    (description
     "Crowbar is a library for testing code, combining
QuickCheck-style property-based testing and the magical bug-finding powers of
@uref{http://lcamtuf.coredump.cx/afl/, afl-fuzz}.")
    (license license:expat)))

(define-public ocaml-timezone
  (package
    (name "ocaml5-timezone")
    (version "0.17.0")
    (source
     (janestreet-git-origin "timezone" version
      "0wf5apsln4clxxndzavxpcwh7zpaf8sf6xnj9jah9jg4r9c8p8zz"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-core ocaml-ppx-jane))
    (home-page "https://github.com/janestreet/timezone")
    (synopsis "Parsing and manipulation of timezone data")
    (description
     "Timezone handles parsing timezone data and create @code{Timezone.t}
that can later be used to manipulate time in core_kernel or core.")
    (license license:expat)))

(define-public ocaml-camlp-streams
  (package
    (name "ocaml5-camlp-streams")
    (version "5.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/camlp-streams")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0r3wvffkzyyk4als78akirxanzbib5hvc3kvwxpk36mlmc38aywh"))))
    (build-system dune-build-system)
    (home-page "https://github.com/ocaml/camlp-streams")
    (synopsis "Stream and Genlex libraries for use with Camlp4 and Camlp5")
    (description
     "This package provides two library modules:

@itemize
@item Stream: imperative streams, with in-place update and memoization of
the latest element produced.
@item Genlex: a small parameterized lexical analyzer producing streams of
tokens from streams of characters.
@end itemize

The two modules are designed for use with Camlp4 and Camlp5: The stream
patterns and stream expressions of Camlp4/Camlp5 consume and produce data of
type 'a Stream.t.  The Genlex tokenizer can be used as a simple lexical
analyzer for Camlp4/Camlp5-generated parsers.

The Stream module can also be used by hand-written recursive-descent parsers,
but is not very convenient for this purpose.

The Stream and Genlex modules have been part of the OCaml standard library for a
long time, and have been distributed as part of the core OCaml system.  They
will be removed from the OCaml standard library at some future point, but will
be maintained and distributed separately in the camlpstreams package.")
    (license license:lgpl2.1)))

(define-public ocaml-re
  (package
    (name "ocaml5-re")
    (version "1.10.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/ocaml-re")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1g0vmpx6ylv8m0w77zarn215pgb4czc6gcpb2fi5da1s307zwr0w"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-seq))
    (native-inputs (list ocaml-ounit))
    (home-page "https://github.com/ocaml/ocaml-re/")
    (synopsis "Regular expression library for OCaml")
    (description
     "Pure OCaml regular expressions with:
@enumerate
@item Perl-style regular expressions (module Re_perl)
@item Posix extended regular expressions (module Re_posix)
@item Emacs-style regular expressions (module Re_emacs)
@item Shell-style file globbing (module Re_glob)
@item Compatibility layer for OCaml's built-in Str module (module Re_str)
@end enumerate")
    (license license:expat)))

(define-public ocaml-alcotest
  (package
    (name "ocaml5-alcotest")
    (version "1.9.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/alcotest")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a8ljwmbm7yp9kvfpfg1153amg7f54gh8jnmv485bhs8am1m0w7c"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "alcotest"
       #:phases (modify-phases %standard-phases
                  (add-after 'unpack 'fix-test-format
                    (lambda _
                      ;; cmdliner changed the format and the tests fail
                      (substitute* "test/e2e/alcotest/failing/unknown_option.expected"
                        (("`")
                         "'")
                        (("\\.\\.\\.")
                         "…")))))))
    (native-inputs (list ocamlbuild))
    (propagated-inputs (list ocaml-astring
                             ocaml-cmdliner
                             ocaml-fmt
                             ocaml-re
                             ocaml-stdlib-shims
                             ocaml-uuidm
                             ocaml-uutf))
    (home-page "https://github.com/mirage/alcotest")
    (synopsis "Lightweight OCaml test framework")
    (description
     "Alcotest exposes simple interface to perform unit tests.  It
exposes a simple TESTABLE module type, a check function to assert test
predicates and a run function to perform a list of unit -> unit test callbacks.
Alcotest provides a quiet and colorful output where only faulty runs are fully
displayed at the end of the run (with the full logs ready to inspect), with a
simple (yet expressive) query language to select the tests to run.")
    (license license:isc)))

;; Base for all packages hosted in the main dune repo.
(define %dune-base
  (package
    (name "ocaml5-dune-base")
    (version "3.22.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/dune")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0gnv5926xmvsna0bvgymj1rr9awkrc9krij6zbjnx90mcf091bsv"))))
    (build-system dune-build-system)
    (home-page "https://github.com/ocaml/dune")
    (synopsis "OCaml build system")
    (description
     "Dune is a build system for OCaml.  It provides a consistent
experience and takes care of the low-level details of OCaml compilation.
Descriptions of projects, libraries and executables are provided in
@file{dune} files following an s-expression syntax.")
    (license license:expat)))

(define-public ocaml5.4-dune-bootstrap
  (package
    (inherit %dune-base)
    (name "ocaml5.4-dune")
    (build-system ocaml-build-system)
    (arguments
     `(#:tests? #f; require odoc
       #:make-flags ,#~(list "release"
                             (string-append "PREFIX=" #$output)
                             (string-append "LIBDIR=" #$output
                                            "/lib/ocaml/site-lib"))
       #:phases
       (modify-phases %standard-phases
         (replace 'configure
           (lambda* (#:key outputs #:allow-other-keys)
             (mkdir-p "src/dune")
             (invoke "./configure")
             #t)))))
    (properties '((hidden? . #t)))))

;; Use this alias for packages built with the default ocaml 5.x compiler.
(define-public dune ocaml5.4-dune-bootstrap)

(define-public ocaml5.0-dune-bootstrap
  (package
    (inherit ocaml5.4-dune-bootstrap)
    (name "ocaml5.0-dune-bootstrap")
    (arguments
     `(,@(package-arguments ocaml5.4-dune-bootstrap)
       #:ocaml ,ocaml-5.0
       #:findlib ,ocaml5.0-findlib))))

(define-public ocaml5.0-dune
  (package
    (inherit ocaml5.0-dune-bootstrap)
    (propagated-inputs
     (list ocaml5.0-dune-configurator))))

(define-public ocaml5.4-csexp
  (package
    (name "ocaml5.4-csexp")
    (version "1.5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml-dune/csexp")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0p3ajswxwc43cvpbmi7c897jhp9z7nlys1qic960cwgpgvfa95d4"))))
    (build-system dune-build-system)
    (arguments
     `(#:tests? #f ;FIXME: needs ppx_expect, but which version?
       #:dune ,ocaml5.4-dune-bootstrap
       #:phases (modify-phases %standard-phases
                  (add-before 'build 'chmod
                    (lambda _
                      (for-each (lambda (file)
                                  (chmod file #o644))
                                (find-files "." ".*")) #t)))))
    (propagated-inputs (list ocaml5.4-result))
    (home-page "https://github.com/ocaml-dune/csexp")
    (synopsis "Parsing and printing of S-expressions in Canonical form")
    (description
     "This library provides minimal support for Canonical
S-expressions.  Canonical S-expressions are a binary encoding of
S-expressions that is super simple and well suited for communication
between programs.

This library only provides a few helpers for simple applications.  If
you need more advanced support, such as parsing from more fancy input
sources, you should consider copying the code of this library given
how simple parsing S-expressions in canonical form is.

To avoid a dependency on a particular S-expression library, the only
module of this library is parameterised by the type of S-expressions.")
    (license license:expat)))

(define-public ocaml5.0-csexp
  (package
    (inherit ocaml5.4-csexp)
    (name "ocaml5.0-csexp")
    (arguments
     `(#:ocaml ,ocaml-5.0
       #:findlib ,ocaml5.0-findlib
       ,@(substitute-keyword-arguments arguments
           ((#:dune _) ocaml5.0-dune-bootstrap))))
    (propagated-inputs
     `(("ocaml-result" ,ocaml5.0-result)))))

;; Use this alias for packages built with the default ocaml 5.x compiler.
(define-public ocaml-csexp ocaml5.4-csexp)

;; Base package for all libraries (not the binary) hosted in the main dune
;; repo.
(define %dune-lib-base
  (package
    (inherit %dune-base)
    (name "ocaml5-dune-lib-base")
    (arguments
     (list
      ;; Several dune libraries don't have standalone test suites.  Various
      ;; issues arise with those that do: some tests create dependency cycles
      ;; with other dune libraries, some have dependencies on vendored code
      ;; (see below), and some are CRAM-style tests with unsatisfied
      ;; environment dependencies.
      #:tests? #f
      ;; Remove vendored code, which is only strictly required to bootstrap
      ;; the dune binary.  Deleting it more selectively would let us run a few
      ;; tests, with the risk that vendored libs will conflict with future
      ;; package definitions.
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'remove-vendor
            (lambda _
              (delete-file-recursively "vendor"))))))))

(define-public ocaml5.4-dune-configurator
  (package
    (inherit %dune-lib-base)
    (name "ocaml5.4-dune-configurator")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "dune-configurator")
       ((#:dune _ #f) ocaml5.4-dune-bootstrap)))
    (propagated-inputs (list ocaml5.4-csexp))
    (synopsis "Dune helper library for gathering system configuration")
    (description
     "Dune-configurator is a small library that helps writing
OCaml scripts that test features available on the system, in order to generate
config.h files for instance.  Among other things, dune-configurator allows one to:

@itemize
@item test if a C program compiles
@item query pkg-config
@item import #define from OCaml header files
@item generate config.h file
@end itemize")))

(define-public ocaml5.0-dune-configurator
  (package
    (inherit ocaml5.4-dune-configurator)
    (name "ocaml5.0-dune-configurator")
    (arguments
     `(,@(package-arguments ocaml5.4-dune-configurator)
       #:dune ,ocaml5.0-dune-bootstrap
       #:ocaml ,ocaml-5.0
       #:findlib ,ocaml5.0-findlib))
    (propagated-inputs (list ocaml5.0-csexp))))

;; Use this version of `dune-configurator` for packages built with the default
;; ocaml 5.x compiler.
(define-public dune-configurator ocaml5.4-dune-configurator)

(define-public ocaml5.4-dune
  (package
    (inherit ocaml5.4-dune-bootstrap)
    (propagated-inputs (list ocaml5.4-dune-configurator))
    (properties '())))

(define-public ocaml5.4-findlib
  (package
    (name "ocaml5.4-findlib")
    (version "1.9.8")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/ocamlfind")
             (commit (string-append "findlib-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1a0mxwf3mwl2n6ryqqsvcg73ly8ji0xi0xa2v1p02695495grkki"))))
    (build-system gnu-build-system)
    (native-inputs (list m4 ocaml))
    (arguments
     (list
      #:tests? #f ;no test suite
      #:parallel-build? #f
      #:make-flags
      #~(if #$(ocaml-native-compiler-available?)
            (list "all" "opt")
            (list "all"))
      #:phases `(modify-phases %standard-phases
                  (replace 'configure
                    (lambda* (#:key inputs outputs #:allow-other-keys)
                      (let ((out (assoc-ref outputs "out")))
                        (invoke "./configure"
                                "-bindir"
                                (string-append out "/bin")
                                "-config"
                                (string-append out "/etc/ocamfind.conf")
                                "-mandir"
                                (string-append out "/share/man")
                                "-sitelib"
                                (string-append out "/lib/ocaml/site-lib")
                                "-with-toolbox"))))
                  (replace 'install
                    (lambda* (#:key outputs #:allow-other-keys)
                      (let ((out (assoc-ref outputs "out")))
                        (invoke "make" "install"
                                (string-append "OCAML_CORE_STDLIB=" out
                                               "/lib/ocaml/site-lib"))))))))
    (home-page "http://projects.camlcity.org/projects/findlib.html")
    (synopsis "Management tool for OCaml libraries")
    (description
     "The \"findlib\" library provides a scheme to manage reusable software
components (packages), and includes tools that support this scheme.  Packages
are collections of OCaml modules for which metainformation can be stored.  The
packages are kept in the file system hierarchy, but with strict directory
structure.  The library contains functions to look the directory up that
stores a package, to query metainformation about a package, and to retrieve
dependency information about multiple packages.  There is also a tool that
allows the user to enter queries on the command-line.  In order to simplify
compilation and linkage, there are new frontends of the various OCaml
compilers that can directly deal with packages.")
    (license license:x11)))

;; Use this alias for packages built with the default ocaml 5.x compiler.
(define-public ocaml-findlib ocaml5.4-findlib)

(define-public ocaml5.0-findlib
  (package
    (inherit ocaml5.4-findlib)
    (name "ocaml5.0-findlib")
    (native-inputs
     (list m4 ocaml-5.0))))

(define-public ocaml-compiler-libs
  (package
    (name "ocaml5-compiler-libs")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/ocaml-compiler-libs")
    (source
     (janestreet-git-origin "ocaml-compiler-libs" version
      "0cs3waqdnf5xv5cv5g2bkjypgqibwlxgkxd5ddmvj5g9d82vm821"))
    (build-system dune-build-system)
    (properties `((upstream-name . "ocaml-compiler-libs")))
    (synopsis "Compiler libraries repackaged")
    (description
     "This package simply repackages the OCaml compiler libraries
so they don't expose everything at toplevel.  For instance, @code{Ast_helper}
is now @code{Ocaml_common.Ast_helper}.")
    (license license:expat)))

(define-public ocaml-dune-chrome-trace
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-chrome-trace")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "chrome-trace")))
    (propagated-inputs (list ocaml-odoc))
    (synopsis "Chrome trace event generation library for ocaml")
    (description
     "This package takes trace data from dune actions and generates a file in
Chrome's trace_event format.  This format is compatible with chrome trace
viewer @code{chrome://tracing}.  This library offers no backwards
compatibility guarantees.")
    (license license:expat)))

(define-public ocaml-dune-build-info
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-build-info")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "dune-build-info")))
    (propagated-inputs (list ocaml-odoc))
    (synopsis "Embeds build information inside an executable")
    (description
     "This package allows one to access information about how the
executable was built, such as the version of the project at which it was built
or the list of statically linked libraries with their versions.  It supports
reporting the version from the version control system during development to
get an precise reference of when the executable was built.")))

(define-public ocaml-dune-xdg
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-xdg")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "xdg")))
    (propagated-inputs (list ocaml-odoc))
    (synopsis "XDG Base Directory Specification library for ocaml")
    (description
     "This ocaml library returns user XDG directories such as XDG_CONFIG_HOME and
XDG_STATE_HOME.")))

(define-public ocaml-pp
  (package
    (name "ocaml5-pp")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml-dune/pp")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1gfd6hrb031qzb54v2zhlfxs54x0vnbaj6a8as07pvpwx7qznyss"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-odoc))
    (native-inputs (list ocaml-ppx-expect))
    (home-page "https://github.com/ocaml-dune/pp")
    (synopsis "Pretty-printing library using boxes and break hints")
    (description
     "This library provides an alternative to the @code{Format} module of the OCaml
standard library.  Pp uses the same concepts of boxes and break hints, and the
final rendering is done to formatter from the @code{Format} module.  However it
defines its own algebra which some might find easier to work with and reason
about.")
    (license license:expat)))

(define-public ocaml-dune-ordering
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-ordering")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "ordering")))
    (synopsis "Dune element ordering")
    (description "This library represents element ordering in OCaml.")))

(define-public ocaml-dune-dyn
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-dyn")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "dyn")))
    (propagated-inputs (list ocaml-pp ocaml-dune-ordering))
    (synopsis "Dune dynamic types")
    (description "This library represents dynamic types in OCaml.")))

(define-public ocaml-dune-fs-io
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-fs-io")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "fs-io")))
    (propagated-inputs (list ocaml-base))
    (synopsis "Dune file system operations")
    (description "This library is a collection of file system operations in OCaml.")))

(define-public ocaml-dune-top-closure
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-top-closure")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "top-closure")))
    (propagated-inputs (list ocaml-base))
    (synopsis "Dune topological closure")
    (description "This library is a generic topological closure in OCaml.")))

(define-public ocaml-stdune
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-stdune")
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "stdune")))
    (propagated-inputs (list ocaml-base
                             ocaml-csexp
                             ocaml-dune-dyn
                             ocaml-dune-fs-io
                             ocaml-dune-ordering
                             ocaml-pp
                             ocaml-dune-top-closure))
    (synopsis "Unstable standard library from Dune")
    (description
     "This library implements the standard functions used by Dune.")))

(define-public ocaml-fiber
  (package
    (name "ocaml5-fiber")
    (home-page "https://github.com/ocaml-dune/fiber")
    (version "3.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "085v1dfxrb4wnkgysghj5q4vr4nx3nxr84rqmy874dr3pk30740n"))))
    (build-system dune-build-system)
    (arguments
     '(#:package "fiber"
       ;; Requires ppx_expect < 0.17.
       #:tests? #f))
    (propagated-inputs (list ocaml-stdune ocaml-dune-dyn))
    (native-inputs (list ocaml-odoc))
    (synopsis "Structured concurrency library")
    (description "This library implements structured concurrency for ocaml.
It offers no backwards compatibility guarantees.")
    (license license:expat)))

(define-public ocaml-dune-ocamlc-loc
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-ocamlc-loc")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "ocamlc-loc")))
    (propagated-inputs (list ocaml-dune-dyn ocaml-odoc))
    (synopsis "Parse ocaml compiler output into structured form")
    (description
     "This library parses ocaml compiler output and returns it as ocaml values.
This library offers no backwards compatibility guarantees.")))

(define-public ocaml-dune-rpc
  (package
    (inherit %dune-lib-base)
    (name "ocaml5-dune-rpc")
    (build-system dune-build-system)
    (arguments
     (substitute-keyword-arguments (package-arguments %dune-lib-base)
       ((#:package _ #f) "dune-rpc")))
    (propagated-inputs (list ocaml-csexp
                             ocaml-dune-ocamlc-loc
                             ocaml-dune-ordering
                             ocaml-dune-dyn
                             ocaml-dune-xdg
                             ocaml-stdune
                             ocaml-pp
                             ocaml-odoc))
    (synopsis "RPC communication with OCaml dune")
    (description "This library controls a running dune instance over RPC.")))

(define-public ocaml-intrinsics-kernel
  (package
    (name "ocaml5-intrinsics-kernel")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ocaml_intrinsics_kernel" version
      "1a85l2cns5g8vnxri1pxrx1zhs2r04bjl2sj2vfpcv9vs8k6pw6r"))
    (home-page "https://github.com/janestreet/ocaml_intrinsics_kernel")
    (build-system dune-build-system)
    (properties `((upstream-name . "ocaml_intrinsics_kernel")))
    (synopsis "Architecture-specific intrinsic operations")
    (description
     "Provides functions to invoke amd64 instructions (such as cmov, min/maxsd, popcnt)
when available, or compatible software implementation on other targets.
See also ocaml_intrinsics library.")
    (license license:expat)))

(define-public ocaml-jane-street-headers
  (package
    (name "ocaml5-jane-street-headers")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/jane-street-headers")
    (source
     (janestreet-git-origin "jane-street-headers" version
      "0hq29ip8k7vyjrjm5hq9bq6b5cmssqlzcsaqi350sp39xg9bhilw"))
    (build-system dune-build-system)
    (synopsis "Jane Street C header files")
    (description "C header files shared between the various Jane Street
packages.")
    (license license:expat)))

(define-public ocaml-num
  (package
    (name "ocaml5-num")
    (version "1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/num")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1m0jvsjxar16bvmq0h3ad3cwnmjxn1wnjhqljya9hahv3dcg8s95"))))
    (build-system dune-build-system)
    (arguments
     `(#:phases (modify-phases %standard-phases
                  (add-after 'unpack 'fix-race
                    (lambda _
                      ;; There's a race between bng.o and bng_generic.c.  Both depend on
                      ;; the architecture specific bng.c, but only the latter declares
                      ;; the dependency.
                      (mkdir-p "_build/default/src")
                      (for-each (lambda (f)
                                  (copy-file f
                                             (string-append "_build/default/"
                                                            f)))
                                (find-files "src" "bng_.*\\.c")))))))
    (home-page "https://github.com/ocaml/num")
    (synopsis "Arbitrary-precision integer and rational arithmetic")
    (description
     "OCaml-Num contains the legacy Num library for
arbitrary-precision integer and rational arithmetic that used to be part of
the OCaml core distribution.")
    (license license:lgpl2.1+)))

(define-public ocaml-bheap
  (package
    (name "ocaml5-bheap")
    (version "2.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/backtracking/bheap")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0b8md5zl4yz7j62jz0bf7lwyl0pyqkxqx36ghkgkbkxb4zzggfj1"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-stdlib-shims))
    (home-page "https://github.com/backtracking/bheap")
    (synopsis "Priority queues for OCaml")
    (description
     "Traditional implementation of priority queues using a binary heap
encoded in a resizable array.")
    ;; With static-linking exception
    (license license:lgpl2.1)))

(define-public ocaml-octavius
  (package
    (name "ocaml5-octavius")
    (version "1.2.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml-doc/octavius")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1c5m51xcn2jv42kjjpklr6g63sgx1k885wfdp1yr4wrmiaj9cbpx"))))
    (build-system dune-build-system)
    (arguments
     `(#:phases (modify-phases %standard-phases
                  (add-before 'build 'make-writable
                    (lambda _
                      (for-each (lambda (file)
                                  (chmod file #o644))
                                (find-files "." ".")) #t)))))
    (properties `((upstream-name . "octavius")))
    (home-page "https://github.com/ocaml-doc/octavius")
    (synopsis "Ocamldoc comment syntax parser")
    (description
     "Octavius is a library to parse the `ocamldoc` comment syntax.")
    (license license:isc)))

(define-public ocaml-ppx-derivers
  (package
    (name "ocaml5-ppx-derivers")
    (version "1.2.1")
    (home-page "https://github.com/ocaml-ppx/ppx_derivers")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url (string-append home-page ".git"))
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yqvqw58hbx1a61wcpbnl9j30n495k23qmyy2xwczqs63mn2nkpn"))))
    (build-system dune-build-system)
    (properties `((upstream-name . "ppx_derivers")))
    (synopsis "Shared @code{@@deriving} plugin registry")
    (description
     "Ppx_derivers is a tiny package whose sole purpose is to allow
ppx_deriving and ppx_type_conv to inter-operate gracefully when linked
as part of the same ocaml-migrate-parsetree driver.")
    (license license:bsd-3)))

(define-public ocaml-sexplib0
  (package
    (name "ocaml5-sexplib0")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/sexplib0")
    (source
     (janestreet-git-origin "sexplib0" version
      "1s6bc7hj7zwrrz7m5c994h0zjx69af9lvx5ayjpg7dsy2h9g17a3"))
    (build-system dune-build-system)
    (synopsis "Base definition of S-expressions and some converters")
    (description
     "Part of Jane Street's Core library.  The Core suite of
libraries is an alternative to OCaml's standard library that was developed by
Jane Street.")
    (license license:expat)))

(define-public ocaml-sexplib
  (package
    (name "ocaml5-sexplib")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/sexplib")
    (source
     (janestreet-git-origin "sexplib" version
      "0q2cgpvayczvcn1a2l765hc4d2ny3hb9yl65lhxrz4gc0q0wq50g"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-num ocaml-parsexp ocaml-sexplib0))
    (synopsis "Library for serializing OCaml values to and from S-expressions")
    (description
     "This package is part of Jane Street's Core library.  Sexplib contains
functionality for parsing and pretty-printing s-expressions.")
    (license license:expat)))

(define-public ocaml-version
  (package
    (name "ocaml5-version")
    (version "3.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocurrent/ocaml-version")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pnw2ym021j48zknhbi1kdiyfv9si8p2l04rdzbv4g51fclsqs92"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-alcotest))
    (properties '((upstream-name . "ocaml-version")))
    (home-page "https://github.com/ocurrent/ocaml-version")
    (synopsis "Manipulate, parse and generate OCaml compiler version strings")
    (description
     "This library provides facilities to parse version numbers of the OCaml
compiler, and enumerates the various official OCaml releases and configuration
variants.")
    (license license:isc)))

(define-public ocaml-menhir
  (package
    (name "ocaml5-menhir")
    (version "20240715")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.inria.fr/fpottier/menhir.git")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0clg9w9a49wixdrk6y5r9kgwd8kfpz5qz6jzq3j4as5li40b297l"))))
    (build-system dune-build-system)
    (inputs (list ocaml))
    (home-page "https://gallium.inria.fr/~fpottier/menhir/")
    (synopsis "Parser generator")
    (description
     "Menhir is a parser generator.  It turns high-level grammar
specifications, decorated with semantic actions expressed in the OCaml
programming language into parsers, again expressed in OCaml.  It is based on
Knuth’s LR(1) parser construction technique.")
    ;; The file src/standard.mly and all files listed in src/mnehirLib.mlpack
    ;; that have an *.ml or *.mli extension are GPL licensed. All other files
    ;; are QPL licensed.
    (license (list license:gpl2+ license:qpl))))

(define-public ocaml-earley
  (package
    (name "ocaml5-earley")
    (version "3.0.0")
    (home-page "https://github.com/rlepigre/ocaml-earley")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url (string-append home-page ".git"))
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vi58zdxchpw6ai0bz9h2ggcmg8kv57yk6qbx82lh47s5wb3mz5y"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-stdlib-shims))
    (synopsis "Parsing library based on Earley Algorithm")
    (description
     "Earley is a parser combinator library base on Earley's
algorithm.  It is intended to be used in conjunction with an OCaml syntax
extension which allows the definition of parsers inside the language.  There
is also support for writing OCaml syntax extensions in a camlp4 style.")
    (license license:cecill-b)))

(define-public ocaml-monolith
  (package
    (name "ocaml5-monolith")
    (version "20210525")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.inria.fr/fpottier/monolith")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1b6jj4ivl9ni8kba7wls4xsqdy8nm7q9mnx9347jvb99dmmlj5mc"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-afl-persistent ocaml-pprint ocaml-seq))
    (home-page "https://gitlab.inria.fr/fpottier/monolith")
    (synopsis "Framework for testing an OCaml library using afl-fuzz")
    (description
     "Monolith offers facilities for testing an OCaml library (for
instance, a data structure implementation) by comparing it against a reference
implementation.  It can be used to perform either random testing or fuzz
testing by using the @code{afl-fuzz} tool.")
    (license license:lgpl3+)))

(define-public ocaml-fix
  (package
    (name "ocaml5-fix")
    (version "20220121")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.inria.fr/fpottier/fix")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15785v43jcbqsw1y653cnb89alrcnbdri1h0w6zl6p7769ja9rdj"))))
    (arguments
     `(;; TODO: add "regenerate" and its dependencies, which are needed for
       ;; tests
       #:tests? #f))
    (build-system dune-build-system)
    (home-page "https://gitlab.inria.fr/fpottier/fix")
    (synopsis "Facilities for memoization and fixed points")
    (description "This package provides helpers with various constructions
that involve memoization and recursion.")
    ;; With static-linking exception
    (license license:lgpl2.0)))

(define-public ocaml-stdcompat
  (package
    (name "ocaml5-stdcompat")
    (version "21.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/thierry-martinez/stdcompat")
             (commit version)))
       (file-name (git-file-name name version))
       (modules '((guix build utils)))
       (snippet
        #~(for-each delete-file
                    '("Makefile.in" "configure")))
       ;; This patch makes the latest release compatible with OCaml 5.4 in the
       ;; sense that all existing compatibility shims will now compile. It
       ;; does not backport OCaml 5.4 features to older compilers. See
       ;; https://github.com/ocamllibs/stdcompat/issues/62.
       (patches (search-patches "ocaml5-stdcompat21.1-ocaml5.4-compat.patch"))
       (sha256
        (base32 "15b36cl1w9x26vbwn6bfkqv9w3ciwb357xasd0hchwycn35s9nm6"))))
    (build-system dune-build-system)
    (arguments
     (list
      #:imported-modules `((guix build gnu-build-system)
                           ,@%dune-build-system-modules)
      #:modules '((guix build dune-build-system)
                  ((guix build gnu-build-system)
                   #:prefix gnu:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'bootstrap
            (assoc-ref gnu:%standard-phases
                       'bootstrap))
          (add-before 'build 'prepare-build
            (lambda _
              (let ((bash (which "bash")))
                (setenv "CONFIG_SHELL" bash)
                (setenv "SHELL" bash)))))))
    (native-inputs (list autoconf automake ocaml ocaml-findlib))
    (home-page "https://github.com/thierry-martinez/stdcompat")
    (synopsis "Compatibility module for OCaml standard library")
    (description
     "This package provides a compatibility module for the OCaml standard library.
It allows programs to use some recent additions to the standard library while
preserving the ability to be compiled on former versions of OCaml.")
    (license license:bsd-2)))

(define-public ocaml-base
  (package
    (name "ocaml5-base")
    (version "0.17.3")
    (home-page "https://github.com/janestreet/base")
    (source
     (janestreet-git-origin "base" version
      "0yyd9cs6qf8bzk4cpga6hh0iiarhyl2kn15ar3jgqgfmg3p6bcyb"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-intrinsics-kernel ocaml-sexplib0))
    (synopsis "Full standard library replacement for OCaml")
    (description
     "Base is a complete and portable alternative to the OCaml standard
library.  It provides all standard functionalities one would expect
from a language standard library.  It uses consistent conventions
across all of its module.

Base aims to be usable in any context.  As a result system dependent
features such as I/O are not offered by Base.  They are instead
provided by companion libraries such as
@url{https://github.com/janestreet/stdio, ocaml-stdio}.")
    (license license:expat)))

(define-public ocaml-base-quickcheck
  (package
    (name "ocaml5-base-quickcheck")
    (version "0.17.1")
    (source
     (janestreet-git-origin "base_quickcheck" version
      "1sa3adxp9milapmm6vbm0p4mn64mqwmjbfghisagc5mndfq39knj"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base
                             ocaml-ppx-base
                             ocaml-ppx-fields-conv
                             ocaml-ppx-let
                             ocaml-ppx-sexp-message
                             ocaml-ppx-sexp-value
                             ocaml-splittable-random
                             ocaml-ppxlib))
    (properties `((upstream-name . "base_quickcheck")))
    (home-page "https://github.com/janestreet/base_quickcheck")
    (synopsis
     "Randomized testing framework, designed for compatibility with Base")
    (description
     "@samp{base-quickcheck} provides randomized testing in the style of
Haskell's Quickcheck library, with support for built-in types as well as
types provided by Base.")
    (license license:expat)))

(define-public ocaml-core
  (package
    (name "ocaml5-core")
    (version "0.17.1")
    (source
     (janestreet-git-origin "core" version
      "1m1nkpd412skknd3lj2gr74v0p3rz7xbsrk2kpar4m15z1r02h2y"))
    (build-system dune-build-system)
    (arguments
     `(#:package "core"
       ;; Require a cyclic dependency: core_extended
       #:tests? #f))
    (propagated-inputs (list ocaml-base
                             ocaml-base-bigstring
                             ocaml-base-quickcheck
                             ocaml-bin-prot
                             ocaml-fieldslib
                             ocaml-jane-street-headers
                             ocaml-jst-config
                             ocaml-ppx-assert
                             ocaml-ppx-base
                             ocaml-ppx-bin-prot
                             ocaml-ppx-diff
                             ocaml-ppx-hash
                             ocaml-ppx-inline-test
                             ocaml-ppx-jane
                             ocaml-ppx-sexp-conv
                             ocaml-ppx-sexp-message
                             ocaml-sexplib
                             ocaml-splittable-random
                             ocaml-stdio
                             ocaml-time-now
                             ocaml-typerep
                             ocaml-variantslib))
    (home-page "https://github.com/janestreet/core")
    (synopsis "Alternative to OCaml's standard library")
    (description "The Core suite of libraries is an alternative to OCaml's
standard library that was developed by Jane Street.")
    ;; Also contains parts of OCaml, relicensed to expat, as permitted
    ;; by OCaml's license for consortium members (see THIRD-PARTY.txt).
    (license license:expat)))

(define-public ocaml-core-kernel
  (package
    (name "ocaml5-core-kernel")
    (version "0.17.0")
    (source
     (janestreet-git-origin "core_kernel" version
      "1nrj8amx76cdgak6j4i9pabnq7hg1hhiw0c3l7mp8d02smwk9dcp"))
    (build-system dune-build-system)
    (arguments
     ;; Cyclic dependency with ocaml-core
     `(#:tests? #f))
    (propagated-inputs (list ocaml-base ocaml-core ocaml-int-repr
                             ocaml-ppx-jane ocaml-uopt))
    (properties `((upstream-name . "core_kernel")))
    (home-page "https://github.com/janestreet/core_kernel")
    (synopsis "System-independent portions of ocaml-core.")
    (description
     "Core_kernel is the system-independent part of Core.  It is aimed for cases when
the full Core is not available, such as in Javascript.")
    (license license:expat)))

(define-public ocaml-core-unix
  (package
    (name "ocaml5-core-unix")
    (version "0.17.1")
    (source
     (janestreet-git-origin "core_unix" version
      "198jzjln8i1p74xw3c284kc0wmh4qy917z3xwv8pq1n1lidh36n4"))
    (build-system dune-build-system)
    (arguments
     ;; test-validate-parsing.t is broken
     `(#:tests? #f))
    (propagated-inputs (list ocaml-core
                             ocaml-core-kernel
                             ocaml-expect-test-helpers-core
                             ocaml-jane-street-headers
                             ocaml-jst-config
                             ocaml-intrinsics
                             ocaml-ppx-diff
                             ocaml-ppx-jane
                             ocaml-ppx-optcomp
                             ocaml-sexplib
                             ocaml-timezone
                             ocaml-spawn))
    (properties `((upstream-name . "core_unix")))
    (home-page "https://github.com/janestreet/core_unix")
    (synopsis "Unix-specific portions of Core")
    (description
     "Unix-specific extensions to some of the modules defined in core and
core_kernel.")
    (license license:expat)))

(define-public ocaml-parsexp
  (package
    (name "ocaml5-parsexp")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/parsexp")
    (source
     (janestreet-git-origin "parsexp" version
      "1mfw44f41kiy3jxbrina3vqrgbi8hdw6l6xsjy8sfcybf3lxkal8"))
    (build-system dune-build-system)
    (inputs (list ocaml-sexplib0 ocaml-base))
    (synopsis "S-expression parsing library")
    (description
     "This library provides generic parsers for parsing S-expressions from
strings or other medium.

The library is focused on performances but still provide full generic
parsers that can be used with strings, bigstrings, lexing buffers,
character streams or any other sources effortlessly.

It provides three different class of parsers:
@itemize
@item
the normal parsers, producing [Sexp.t] or [Sexp.t list] values
@item
the parsers with positions, building compact position sequences so
that one can recover original positions in order to report properly
located errors at little cost
@item
the Concrete Syntax Tree parsers, produce values of type
@code{Parsexp.Cst.t} which record the concrete layout of the s-expression
syntax, including comments
@end itemize

This library is portable and doesn't provide IO functions.  To read
s-expressions from files or other external sources, you should use
parsexp_io.")
    (license license:expat)))

(define-public ocaml-stdio
  (package
    (name "ocaml5-stdio")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/stdio")
    (source
     (janestreet-git-origin "stdio" version
      "1l3da9qri8d04440ps51j9ffh6bpk8j11mda4lidcndkmr94r19p"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-sexplib0))
    (synopsis "Standard IO library for OCaml")
    (description
     "Stdio implements simple input/output functionalities for OCaml.  It
re-exports the input/output functions of the OCaml standard libraries using
a more consistent API.")
    (license license:expat)))

(define-public ocaml-crunch
  (package
    (name "ocaml5-crunch")
    (version "4.0.0")
    (home-page "https://github.com/mirage/ocaml-crunch")
    (source
     (origin
       (method url-fetch)
       (uri (string-append home-page
                           "/releases/download/v4.0.0/crunch-4.0.0.tbz"))
       (sha256
        (base32 "16xq8hlid8725qghkrjws0y718aaskvcdk7rn1666v7d548qv6wk"))))
    (build-system dune-build-system)
    (arguments
     `(#:tests? #f))
    (propagated-inputs (list ocaml-cmdliner ocaml-ptime))
    (synopsis "Convert a filesystem into a static OCaml module")
    (description
     "`ocaml-crunch` takes a directory of files and compiles them into a standalone
OCaml module which serves the contents directly from memory.  This can be
convenient for libraries that need a few embedded files (such as a web server)
and do not want to deal with all the trouble of file configuration.")
    (license license:isc)))

(define-public ocaml-cinaps
  ;; This commit removes an unused dependency on ocaml-ppx-jane. It avoids a
  ;; dependency cycle between ocaml-ppx-jane and ocaml-ppxlib.
  (let ((commit "d974bb2db3ab1ab14e81f989b5bdb609462bff47")
        (revision "0"))
    (package
      (name "ocaml5-cinaps")
      (version (git-version "0.15.1" revision commit))
      (home-page "https://github.com/ocaml-ppx/cinaps")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url home-page)
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "00kb04vqlnk1pynqjhna5qhn8790ab17baxf4na5py1l1h1js8qx"))))
      (build-system dune-build-system)
      (propagated-inputs (list ocaml-re))
      (synopsis "Trivial metaprogramming tool for OCaml")
      (description
       "Cinaps is a trivial Metaprogramming tool using the OCaml toplevel.  It is based
on the same idea as expectation tests.  The user writes some OCaml code inside
special comments and cinaps makes sure that what follows is what is printed by
the OCaml code.")
      (license license:expat))))

(define-public ocaml-ppxlib
  (package
    (name "ocaml5-ppxlib")
    (version "0.37.0")
    (home-page "https://github.com/ocaml-ppx/ppxlib")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0h87qjhc6v39ci4avi6q190p4k8jq71p1ch62c6n49s19z0d3ry7"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "ppxlib"
       #:phases (modify-phases %standard-phases
                  (add-after 'unpack 'fix-test-format
                    (lambda _
                      ;; Since sexplib >= 0.15, error formatting has changed
                      (substitute* "test/driver/exception_handling/run.t"
                        (("\\(Failure ")
                         "Failure("))
                      (substitute* "test/base/test.ml"
                        (("Invalid_argument \\((.*)\\)." _ m)
                         (string-append "Invalid_argument " m "."))
                        (("\\(Invalid_argument (.*)\\)" _ m)
                         (string-append "Invalid_argument " m ".")))
                      (substitute* "test/ppx_import_support/test.ml"
                        (("\\(Failure")
                         "Failure")
                        (("  \"(Some ppx-es.*)\")" _ m)
                         (string-append " \"" m "\".")))))
                  (add-after 'fix-test-format 'fix-egrep
                    (lambda _
                      ;; egrep is obsolescent; using grep -E
                      (substitute* "test/expansion_context/run.t"
                        (("egrep")
                         "grep -E")))))))
    (propagated-inputs (list ocaml-compiler-libs ocaml-cmdliner
                             ocaml-ppx-derivers ocaml-sexplib0
                             ocaml-stdlib-shims))
    (native-inputs (list ocaml-stdio ocaml-cinaps ocaml-base))
    (synopsis "Base library and tools for ppx rewriters")
    (description
     "A comprehensive toolbox for ppx development.  It features:
@itemize
@item an OCaml AST / parser / pretty-printer snapshot, to create a full frontend
independent of the version of OCaml;
@item a library for library for ppx rewriters in general, and type-driven code
generators in particular;
@item
a feature-full driver for OCaml AST transformers;
@item a quotation mechanism allowing to write values representing the
OCaml AST in the OCaml syntax;
@item a generator of open recursion classes from type definitions.
@end itemize")
    (license license:expat)))

(define-public ocaml-ppx-cold
  (package
    (name "ocaml5-ppx-cold")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/ppx_cold")
    (source
     (janestreet-git-origin "ppx_cold" version
      "1l0gg8dyjawb71nz6w4r3svi0jbjk0qlmw9r3bzb0jylqsanlmkw"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "ppx_cold")))
    (synopsis "Syntax extension for indicating cold path")
    (description
     "This package contains an syntax extension to indicate that the code is
on the cold path and should be kept out of the way to avoid polluting the
instruction cache on the hot path.  See also
https://github.com/ocaml/ocaml/issues/8563.")
    (license license:expat)))

(define-public ocaml-ppx-here
  (package
    (name "ocaml5-ppx-here")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_here" version
      "1hr6ymfkz5xhsciia8bi23mnlx94h4345njp9r7k9f1nzxr0xg69"))
    (build-system dune-build-system)
    (arguments
     ;; broken tests
     `(#:tests? #f))
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "ppx_here")))
    (home-page "https://github.com/janestreet/ppx_here")
    (synopsis "Expands [%here] into its location")
    (description "Part of the Jane Street's PPX rewriters collection.")
    (license license:expat)))

(define-public ocaml-ppx-optcomp
  (package
    (name "ocaml5-ppx-optcomp")
    (version "0.17.1")
    (home-page "https://github.com/janestreet/ppx_optcomp")
    (source
     (janestreet-git-origin "ppx_optcomp" version
      "0z7nmjyd7qjyvap97cxqbxs8y28pjf0xk1ai4cncx4c68lrmhbws"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-stdio ocaml-ppxlib))
    (properties `((upstream-name . "ppx_optcomp")))
    (synopsis "Optional compilation for OCaml")
    (description
     "Ppx_optcomp stands for Optional Compilation.  It is a tool
used to handle optional compilations of pieces of code depending of the word
size, the version of the compiler, ...")
    (license license:expat)))

(define-public ocaml-ppxlib-jane
  (package
    (name "ocaml5-ppxlib-jane")
    (version "0.17.4")
    (source
     (janestreet-git-origin "ppxlib_jane" version
      "1vc0hi73b3hsfkrl83jgz777hz4whyb0z4y4qr8ynvif7mlpp8bj"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-ppxlib))
    (properties `((upstream-name . "ppx_jane")))
    (home-page "https://github.com/janestreet/ppxlib_jane")
    (synopsis "Utilities for working with Jane Street AST constructs")
    (description "Part of the Jane Street's PPX rewriters collection.")
    (license license:expat)))

(define-public ocaml-tyxml
  (package
    (name "ocaml5-tyxml")
    (version "4.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocsigen/tyxml")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bh66wknc7sx2r63kscp0hg6h73dkv6qpkx0cdz2qp7p28pg2ixz"))))
    (build-system dune-build-system)
    (inputs (list ocaml-re ocaml-seq ocaml-uutf))
    (native-inputs (list ocaml-alcotest))
    (arguments
     `(#:package "tyxml"))
    (home-page "https://github.com/ocsigen/tyxml/")
    (synopsis "TyXML is a library for building correct HTML and SVG documents")
    (description
     "TyXML provides a set of convenient combinators that uses the
OCaml type system to ensure the validity of the generated documents.  TyXML can
be used with any representation of HTML and SVG: the textual one, provided
directly by this package, or DOM trees (@code{js_of_ocaml-tyxml}) virtual DOM
(@code{virtual-dom}) and reactive or replicated trees (@code{eliom}).  You can
also create your own representation and use it to instantiate a new set of
combinators.")
    (license license:lgpl2.1)))

(define-public ocaml-xml-light
  (package
    (name "ocaml5-xml-light")
    (version "2.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ncannasse/xml-light")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bic3bw4srbnahxn0fhb6lklid8xwdscpbsvv9gy9ip1bivk6am6"))))
    (build-system dune-build-system)
    (home-page "https://github.com/ncannasse/xml-light")
    (synopsis "Minimal XML parser & printer for OCaml")
    (description
     "Xml-Light provides functions to parse an XML document into an OCaml data
structure, work with it, and print it back to an XML document.  It also
supports DTD parsing and checking, and is entirely written in OCaml, hence it
does not require additional C libraries.")
    (license license:lgpl2.1+)))

(define-public ocaml-yojson
  (package
    (name "ocaml5-yojson")
    (version "2.0.2")
    (home-page "https://github.com/ocaml-community/yojson")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url (string-append home-page ".git"))
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1habsh00ihjhk1g1csxqg3hj8izk5zvgc7wm579wyjw35vzcmwr1"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "yojson"))
    (propagated-inputs (list ocaml-seq))
    (native-inputs (list ocaml-alcotest ocaml-cppo))
    (synopsis "Low-level JSON library for OCaml")
    (description
     "Yojson is an optimized parsing and printing library for the
JSON format.  It addresses a few shortcomings of json-wheel including 2x
speedup, polymorphic variants and optional syntax for tuples and variants.
@code{ydump} is a pretty printing command-line program provided with the
yojson package.  The program @code{atdgen} can be used to derive OCaml-JSON
serializers and deserializers from type definitions.")
    (license license:bsd-3)))

(define-public ocaml-ppx-yojson-conv-lib
  (package
    (name "ocaml5-ppx-yojson-conv-lib")
    (version "0.17.0")
    (build-system dune-build-system)
    (source
     (janestreet-git-origin "ppx_yojson_conv_lib" version
      "0nd9vghqbgpam17n4lrcwp88n67q98x0dr86d921760y05q2js2w"))
    (propagated-inputs (list ocaml-yojson))
    (properties `((upstream-name . "ppx_yojson_conv_lib")))
    (home-page "https://github.com/janestreet/ppx_yojson_conv_lib")
    (synopsis "Runtime library used by ocaml PPX yojson converter")
    (description "ppx_yojson_conv_lib is the runtime library used by
ppx_yojson_conv, a ppx rewriter that can be used to convert ocaml types
to a @code{Yojson.Safe} value.")
    (license license:expat)))

(define-public ocaml-ppx-yojson-conv
  (package
    (name "ocaml5-ppx-yojson-conv")
    (version "0.17.1")
    (build-system dune-build-system)
    (source
     (janestreet-git-origin "ppx_yojson_conv" version
      "1cpl74k2ic3y0mv0r4jakspy4l7jg3xw9a2ffvqj0yyabwvsx3a0"))
    (propagated-inputs (list ocaml-base
                             ocaml-capitalization
                             ocaml-ppx-js-style
                             ocaml-ppx-yojson-conv-lib
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_yojson_conv")))
    (home-page "https://github.com/janestreet/ppx_yojson_conv")
    (synopsis "[@@deriving] plugin to generate Yojson conversion functions")
    (description "ppx_yojson is a ppx rewriter that can be used to convert
OCaml types to a @code{Yojson.Safe} value.")
    (license license:expat)))

(define-public ocaml-ppx-compare
  (package
    (name "ocaml5-ppx-compare")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_compare" version
      "13g1g0f8z40yjiipwp07rsi6wp2mhq5hhdn0z5jq1l6sqvsw21dq"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib ocaml-ppxlib-jane))
    (properties `((upstream-name . "ppx_compare")))
    (home-page "https://github.com/janestreet/ppx_compare")
    (synopsis "Generation of comparison functions from types")
    (description
     "Generation of fast comparison functions from type expressions
and definitions.  Ppx_compare is a ppx rewriter that derives comparison functions
from type representations.  The scaffolded functions are usually much faster
than ocaml's Pervasives.compare.  Scaffolding functions also gives you more
flexibility by allowing you to override them for a specific type and more safety
by making sure that you only compare comparable values.")
    (license license:expat)))


(define-public ocaml-ppx-enumerate
  (package
    (name "ocaml5-ppx-enumerate")
    (version "0.17.0")
    (source
     (janestreet-git-origin
      "ppx_enumerate" version
      "1vkn3ii16974p68n97187wz062ksp9al3nmxy1jdsywzkp36p832"))
    (build-system dune-build-system)
    (propagated-inputs
     (list ocaml-base ocaml-ppxlib ocaml-ppxlib-jane))
    (properties `((upstream-name . "ppx_enumerate")))
    (home-page "https://github.com/janestreet/ppx_enumerate")
    (synopsis "Generate a list containing all values of a finite type")
    (description "Ppx_enumerate is a ppx rewriter which generates a definition
for the list of all values of a type (for a type which only has finitely
many values).")
    (license license:expat)))

(define-public ocaml-ppx-globalize
  (package
   (name "ocaml5-ppx-globalize")
   (version "0.17.2")
   (source
    (janestreet-git-origin
     "ppx_globalize" version
     "0ajxbfwvckwn6d11bbrfjs3hb74wvh210lxg3d97l3bqzz5fm4g6"))
   (build-system dune-build-system)
   (propagated-inputs (list ocaml-base ocaml-ppxlib-jane ocaml-ppxlib))
   (properties `((upstream-name . "ppx_globalize")))
   (home-page "https://github.com/janestreet/ppx_globalize")
   (synopsis "Generates functions to copy local values to the global heap")
   (description "Part of the Jane Street's PPX rewriters collection.")
   (license license:expat)))

(define-public ocaml-ppx-js-style
  (package
    (name "ocaml5-ppx-js-style")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_js_style" version
      "13hkdvb92c9ll3mq7mvksj8pndbxhmyhghlpwk9rcm8nmziqcqb0"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-octavius ocaml-ppxlib))
    (properties `((upstream-name . "ppx_js_style")))
    (home-page "https://github.com/janestreet/ppx_js_style")
    (synopsis "Code style checker for Jane Street Packages")
    (description
     "This package is a no-op ppx rewriter.  It is used as a
@code{lint} tool to enforce some coding conventions across all Jane Street
packages.")
    (license license:expat)))

(define-public ocaml-ppx-sexp-conv
  (package
    (name "ocaml5-ppx-sexp-conv")
    (version "0.17.1")
    (home-page "https://github.com/janestreet/ppx_sexp_conv")
    (source
     (janestreet-git-origin "ppx_sexp_conv" version
      "0b6nkxz7mwfvgfmpcvd3gha6rkdr24c79wiz42030jyd1yw6a0n9"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib ocaml-ppxlib-jane))
    (properties `((upstream-name . "ppx_sexp_conv")))
    (synopsis
     "@code{[@@deriving]} plugin to generate S-expression conversion functions")
    (description "Part of the Jane Street's PPX rewriters collection.")
    (license license:expat)))

(define-public ocaml-ppx-hash
  (package
    (name "ocaml5-ppx-hash")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_hash" version
      "0zxb1n9zx4k44hilibdgasrq45y965ywx7h8pij3c6knh4pc400q"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-compare ocaml-ppx-sexp-conv
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_hash")))
    (home-page "https://github.com/janestreet/ppx_hash")
    (synopsis
     "Generation of hash functions from type expressions and definitions")
    (description "This package is a collection of ppx rewriters that generate
hash functions from type exrpessions and definitions.")
    (license license:expat)))

(define-public ocaml-ppx-assert
  (package
    (name "ocaml5-ppx-assert")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_assert" version
      "1h0gynscd3d9vdx1rf6cf281cn8sw3gxp6z5vl4smypsa5sb1p53"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base
                             ocaml-ppx-cold
                             ocaml-ppx-compare
                             ocaml-ppx-here
                             ocaml-ppx-sexp-conv
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_assert")))
    (home-page "https://github.com/janestreet/ppx_assert")
    (synopsis
     "Assert-like extension nodes that raise useful errors on failure")
    (description "This package contains assert-like extension nodes that raise
useful errors on failure.")
    (license license:expat)))

(define-public ocaml-markup
  (package
    (name "ocaml5-markup")
    (version "1.0.3")
    (home-page "https://github.com/aantron/markup.ml")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url (string-append home-page ".git"))
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1acgcbhx4rxx92rf65lsns588d6zzfrin2pnpkx24jw5vbgz7idn"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "markup"))
    (propagated-inputs (list ocaml-uchar ocaml-uutf ocaml-lwt))
    (native-inputs (list ocaml-ounit2 pkg-config))
    (synopsis "Error-recovering functional HTML5 and XML parsers and writers")
    (description
     "Markup.ml provides an HTML parser and an XML parser.  The
parsers are wrapped in a simple interface: they are functions that transform
byte streams to parsing signal streams.  Streams can be manipulated in various
ways, such as processing by fold, filter, and map, assembly into DOM tree
structures, or serialization back to HTML or XML.

Both parsers are based on their respective standards.  The HTML parser, in
particular, is based on the state machines defined in HTML5.

The parsers are error-recovering by default, and accept fragments.  This makes
it very easy to get a best-effort parse of some input.  The parsers can,
however, be easily configured to be strict, and to accept only full documents.

Apart from this, the parsers are streaming (do not build up a document in
memory), non-blocking (can be used with threading libraries), lazy (do not
consume input unless the signal stream is being read), and process the input in
a single pass.  They automatically detect the character encoding of the input
stream, and convert everything to UTF-8.")
    (license license:bsd-3)))

(define-public ocaml-jst-config
  (package
    (name "ocaml5-jst-config")
    (version "0.17.0")
    (source
     (janestreet-git-origin "jst-config" version
      "1dy345p6825wyhpv6drlrl9gqwcgx341a5k3pnvfnxpcc6mkw167"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-assert ocaml-stdio
                             dune-configurator))
    (home-page "https://github.com/janestreet/jst-config")
    (synopsis "Compile-time configuration for Jane Street libraries")
    (description
     "Defines compile-time constants used in Jane Street libraries
such as Base, Core, and Async.  This package has an unstable interface; it is
intended only to share configuration between different packages from Jane
Street.  Future updates may not be backward-compatible, and we do not
recommend using this package directly.")
    (license license:expat)))

(define-public ocaml-ppx-base
  (package
    (name "ocaml5-ppx-base")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_base" version
      "14lvhy842fjjm2qwqhxkqig4mc5s439rbkd87mlys86byzrdrkpy"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-ppx-compare
                             ocaml-ppx-cold
                             ocaml-ppx-enumerate
                             ocaml-ppx-globalize
                             ocaml-ppx-hash
                             ocaml-ppx-js-style
                             ocaml-ppx-sexp-conv
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_base")))
    (home-page "https://github.com/janestreet/ppx_base")
    (synopsis "Base set of ppx rewriters")
    (description
     "Ppx_base is the set of ppx rewriters used for Base.

Note that Base doesn't need ppx to build, it is only used as a
verification tool.")
    (license license:expat)))

(define-public ocaml-time-now
  (package
    (name "ocaml5-time-now")
    (version "0.17.0")
    (source
     (janestreet-git-origin "time_now" version
      "1abn5fqqixlj1jbqb6vwysn48m0fv9cp7jyw5nfkkyxivw9xccvd"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-jane-street-headers
                             ocaml-jst-config ocaml-ppx-base ocaml-ppx-optcomp))
    (properties `((upstream-name . "time_now")))
    (home-page "https://github.com/janestreet/time_now")
    (synopsis "Reports the current time")
    (description
     "Provides a single function to report the current time in nanoseconds
since the start of the Unix epoch.")
    (license license:expat)))

(define-public ocaml-ppx-inline-test
  (package
    (name "ocaml5-ppx-inline-test")
    (version "0.17.1")
    (home-page "https://github.com/janestreet/ppx_inline_test")
    (source
     (janestreet-git-origin "ppx_inline_test" version
      "1y7lkj20r0kv8pziwny314yq4xirmqa6sjklxjy3an8ysmsc7l60"))
    (build-system dune-build-system)
    (arguments
     `(#:tests? #f)) ;see home page README for further information
    (propagated-inputs (list ocaml-base
                             ocaml-compiler-libs
                             ocaml-sexplib0
                             ocaml-stdio
                             ocaml-ppxlib
                             ocaml-time-now))
    (properties `((upstream-name . "ppx_inline_test")))
    (synopsis "Syntax extension for writing in-line tests in ocaml code")
    (description
     "This package contains a syntax extension for writing
in-line tests in ocaml code.  It is part of Jane Street's PPX rewriters
collection.")
    (license license:expat)))

(define-public ocaml-ppx-expect
  (package
    (name "ocaml5-ppx-expect")
    (version "0.17.3")
    (source
     (janestreet-git-origin "ppx_expect" version
      "1knjg29hawci3hicv3wn2hlws88xn8rgbywqwrspg32qf6kpg1kr"))
    (build-system dune-build-system)
    (arguments
     ;; Cyclic dependency with ocaml-ppx-jane
     `(#:tests? #f))
    (propagated-inputs (list ocaml-base
                             ocaml-ppx-here
                             ocaml-ppx-inline-test
                             ocaml-stdio
                             ocaml-ppxlib
                             ocaml-re))
    (properties `((upstream-name . "ppx_expect")))
    (home-page "https://github.com/janestreet/ppx_expect")
    (synopsis "Cram like framework for OCaml")
    (description
     "Expect-test is a framework for writing tests in OCaml, similar
to Cram.  Expect-tests mimics the existing inline tests framework with the
@code{let%expect_test} construct.  The body of an expect-test can contain
output-generating code, interleaved with @code{%expect} extension expressions
to denote the expected output.")
    (license license:expat)))

(define-public ocaml-expect-test-helpers-core
  (package
    (name "ocaml5-expect-test-helpers-core")
    (version "0.17.0")
    (source
     (janestreet-git-origin "expect_test_helpers_core" version
      "0rmvr0spshh1la6gglzhk501sh9qpnhqk1m56yfm091pr5kl6ydy"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base
                             ocaml-base-quickcheck
                             ocaml-core
                             ocaml-ppx-jane
                             ocaml-sexp-pretty
                             ocaml-stdio
                             ocaml-re))
    (properties `((upstream-name . "expect_test_helpers_core")))
    (home-page "https://github.com/janestreet/expect_test_helpers_core")
    (synopsis "Helpers for writing tests with expect-ppx")
    (description
     "Expect_test_helpers_core is a library intended for use with expect tests,
i.e. the let%expect_test syntax.")
    (license license:expat)))

(define %ocaml-odoc-base
  (package
    (name "ocaml5-odoc-base")
    (version "3.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/odoc")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xfgg4zzkmfgw1jdpcdy38iz5nd86bddmbzip5xiaq1f4wpmxlc7"))))
    (build-system dune-build-system)
  (home-page "https://github.com/ocaml/odoc")
    (synopsis "OCaml documentation generator")
    (description "Odoc is a documentation generator for OCaml.  It reads
@emph{doc comments}, delimited with @code{(** ... *)}, and outputs
@acronym{HTML}.

Text inside doc comments is marked up in ocamldoc syntax.  Odoc's main
advantage over ocamldoc is an accurate cross-referencer, which handles the
complexity of the OCaml module system.")
  (license license:isc)))

(define-public ocaml-odoc-parser
  (package
    (inherit %ocaml-odoc-base)
    (name "ocaml5-odoc-parser")
    (arguments
     `(#:package "odoc-parser"))
    (propagated-inputs (list ocaml-astring ocaml-camlp-streams ocaml-fpath
                             ocaml-result ocaml-uutf))
    (native-inputs (list ocaml-ppx-expect ocaml-cppo ocaml-tyxml))
    (home-page "https://github.com/ocaml/odoc")
    (synopsis "Parser for ocaml documentation comments")
    (description
     "This package provides a library for parsing the contents of OCaml
documentation comments, formatted using Odoc syntax, an extension of the
language understood by ocamldoc.")))

(define-public ocaml-odoc
  (package
    (inherit %ocaml-odoc-base)
    (name "ocaml5-odoc")
    (arguments
     `(#:package "odoc"
       #:phases (modify-phases %standard-phases
                  (add-after 'unpack 'fix-test
                    (lambda _
                      ;; test results expects #!/bin/sh but gets a store path instead
                      (substitute* "test/xref2/with.t/run.t"
                        (("#!/bin/sh")
                         (string-append "#!"
                                        (which "sh")))))))))
    (inputs (list ocaml-astring
                  ocaml-cmdliner
                  ocaml-crunch
                  ocaml-fmt
                  ocaml-fpath
                  ocaml-logs
                  ocaml-odoc-parser
                  ocaml-re
                  ocaml-result
                  ocaml-sexplib
                  ocaml-tyxml))
    (native-inputs (list ocaml-alcotest
                         ocaml-bos
                         ocaml-cppo
                         ocaml-lwt
                         ocaml-markup
                         ocaml-menhir
                         ocaml-ppx-expect
                         ocaml-version
                         ocaml-yojson
                         jq))))

(define-public ocaml-gg
  (package
    (name "ocaml5-gg")
    (version "1.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url "https://erratique.ch/repos/gg/")
                     (commit (string-append "v" version))))
              (file-name (git-file-name name version))
              (sha256
               (base32 "0zv4h6r2cfdmqi493qq6cafkcd2wnr22n2ny2f6a369schmna7id"))))
    (build-system ocaml-build-system)
    (arguments
     '(#:build-flags '("build" "--tests" "true")
       #:phases (modify-phases %standard-phases
                  (delete 'configure))))
    (native-inputs (list ocamlbuild ocaml-topkg opam-installer))
    (home-page "https://erratique.ch/software/gg")
    (synopsis "Basic types and tools for computer graphics in OCaml")
    (description "Gg provides basic types for computer graphics.  It defines
types and functions for floats, vectors, points, sizes, matrices, quaternions,
axis-aligned boxes, colors, color spaces, and raster data.")
    (license license:isc)))

(define-public ocaml-ocp-indent
  (package
    (name "ocaml5-ocp-indent")
    (version "1.8.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/OCamlPro/ocp-indent")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1dvcl108ir9nqkk4mjm9xhhj4p9dx9bmg8bnms54fizs1x3x8ar3"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-cmdliner))
    (home-page "https://www.typerex.org/ocp-indent.html")
    (synopsis "Tool to indent OCaml programs")
    (description
     "Ocp-indent is based on an approximate, tolerant OCaml parser
and a simple stack machine.  Presets and configuration options are available,
with the possibility to set them project-wide.  It supports the most common
syntax extensions, and it is extensible for others.")
    (license license:lgpl2.1)))

(define %ocaml-ocamlformat-base
  (let ((commit
         ;; Update for compatibility with dune 3.22:
         ;; https://github.com/ocaml-ppx/ocamlformat/pull/2789
         "1534010a9252edebc0b773ac8b993ae986ad0a80")
        (revision "0"))
    (package
      (name "ocaml5-ocamlformat-base")
      (version (git-version "0.29.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/ocaml-ppx/ocamlformat")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "05ip7c456idw90vxi2v5zh1xhn7r0h6qf2vms00sbbcw541fn60s"))))
      (build-system dune-build-system)
      (home-page "https://github.com/ocaml-ppx/ocamlformat")
      (synopsis "Auto-formatter for OCaml code")
      (description "OCamlFormat is a tool to automatically format OCaml code in
a uniform style.")
      (license license:expat))))

(define-public ocaml-ocamlformat-lib
  (package
    (inherit %ocaml-ocamlformat-base)
    (name "ocaml5-ocamlformat-lib")
    (arguments
     '(#:package "ocamlformat-lib"))
    (propagated-inputs (list ocaml-astring
                             ocaml-csexp
                             ocaml-version
                             ocaml-base
                             ocaml-camlp-streams
                             ocaml-cmdliner
                             ocaml-dune-build-info
                             ocaml-either
                             ocaml-fix
                             ocaml-fpath
                             ocaml-odoc
                             ocaml-stdio
                             ocaml-uuseg
                             ocaml-uutf))
    (native-inputs (list ocaml-menhir
                         ;; for tests
                         git-minimal/pinned ocaml-alcotest ocaml-ocp-indent))
    (synopsis "Auto-formatting library for OCaml code")
    (description
     "This is the core library of the ocamlformat tool.  It's used to format OCaml
code in a uniform style.")))

(define-public ocaml-ocamlformat-rpc-lib
  (package
    (inherit %ocaml-ocamlformat-base)
    (name "ocaml5-ocamlformat-rpc-lib")
    (arguments
     '(#:package "ocamlformat-rpc-lib"))
    (propagated-inputs (list ocaml-csexp ocaml-odoc))
    (synopsis "RPC interface for ocamlformat")
    (description
     "OCamlFormat is a tool to automatically format OCaml code in a uniform style.
This package defines an RPC interface to OCamlFormat.")))

(define-public ocaml-ocamlformat
  (package
    (inherit %ocaml-ocamlformat-base)
    (name "ocaml5-ocamlformat")
    (arguments
     '(#:package "ocamlformat"
       #:phases (modify-phases %standard-phases
                  (add-after 'unpack 'remove-unrelated-tests
                    (lambda _
                      ;; Tests related to ocamlformat-rpc-lib
                      (delete-file-recursively "test/rpc"))))))
    (propagated-inputs (list ocaml-ocamlformat-lib
                             ocaml-csexp
                             ocaml-version
                             ocaml-cmdliner
                             ocaml-odoc
                             ocaml-re))
    (native-inputs (list ocaml-menhir ocaml-alcotest ocaml-ocp-indent))))

(define-public ocaml-graphics
  (package
    (name "ocaml5-graphics")
    (version "5.1.2")
    (home-page "https://github.com/ocaml/graphics")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1q20f8y6ijxbvzik2ns4yl3w54q5z8kd0pby8i8c64a04hvly08m"))))
    (build-system dune-build-system)
    (propagated-inputs (list libx11))
    (synopsis "Portable drawing primatives")
    (description
     "The graphics library provides a set of portable drawing primitives.
Drawing takes place in a separate window that is created when
Graphics.open_graph is called.  This library used to be distributed with OCaml
up to OCaml 4.08.")
    (license license:lgpl2.1+)))

(define-public ocaml-graph
  (package
    (name "ocaml5-graph")
    (version "2.2.0")
    (home-page "https://github.com/backtracking/ocamlgraph/")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url home-page)
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "02f4iyrnnhi7kam7qrnny76vbdh1q68748bcrq02cy8wa79chp3r"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "ocamlgraph"))
    (native-inputs (list ocaml-graphics))
    (properties `((upstream-name . "ocamlgraph")))
    (synopsis "Generic graph data structures for OCaml")
    (description
     "This library defines a set of graph data structures and algorithms
to operate on them.")
    (license license:lgpl2.1)))

(define-public ocaml-extlib
  (package
    (name "ocaml5-extlib")
    (version "1.8.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://ygrek.org/p/release/ocaml-extlib/"
                           "extlib-" version ".tar.gz"))
       (sha256
        (base32 "0w2xskv8hl0fwjri68q5bpf6n36ab4fp1q08zkfqw2i807q7fhln"))))
    (build-system dune-build-system)
    (arguments
     (list
      #:package "extlib"))
    (native-inputs (list ocaml-cppo))
    (home-page "https://github.com/ygrek/ocaml-extlib")
    (synopsis "Complete and small extension for OCaml standard library")
    (description
     "This library adds new functions to OCaml standard library
modules, modifies some functions in order to get better performances or
safety (tail-recursive) and also provides new modules which should be useful
for day to day programming.")
    ;; With static-linking exception
    (license license:lgpl2.1+)))

(define-public ocaml-0install-solver
  (package
    (name "ocaml5-0install-solver")
    (version "2.18")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/0install/0install")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hm72k355qwgh16hngmnd77bgawf20ipnqxfncdzl10rqrc0640b"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "0install-solver"))
    (native-inputs (list ocaml-ounit2))
    (home-page "https://docs.0install.net/developers/solver/")
    (synopsis "Package dependency solver")
    (description
     "This package provides a package dependency resolver based on a SAT solver.  This
was originally written for the 0install package manager, but is now generic and
is also used as a solver backend for opam.  The SAT solver is based on
@code{MiniSat} (http://minisat.se/Papers.html) and the application to package
management is based on OPIUM (Optimal Package Install/Uninstall Manager).
0install-solver uses a (novel?) strategy to find the optimal solution extremely
quickly (even for a SAT-based solver).")
    (license license:lgpl2.1+)))

(define-public ocaml-cudf
  (package
    (name "ocaml5-cudf")
    (version "0.10")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/irill/cudf")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1lvrmpscbk1kjv5ag5bzlzv520xk5zw2haf6q7chvz98gcm9g0hk"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-extlib))
    (native-inputs (list ocaml-ounit2))
    (home-page "https://www.mancoosi.org/cudf/")
    (synopsis "CUDF library (part of the Mancoosi tools)")
    (description
     "@acronym{CUDF, Common Upgradeability Description Format} is a format for
describing upgrade scenarios in package-based software distributions.")
    ;; With static-linking exception
    (license license:lgpl2.1+)))

(define-public ocaml-mccs
  (package
    (name "ocaml5-mccs")
    (version "1.1+19")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/AltGr/ocaml-mccs")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1x1y5rhj4f0xakbgfn9f90a9xy09v99p8mc42pbnam5kghyjmxy6"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-cudf))
    (home-page "https://www.i3s.unice.fr/~cpjm/misc/")
    (synopsis "Upgrade path problem solver")
    (description
     "Mccs (Multi Criteria CUDF Solver) is a CUDF problem solver.
Mccs take as input a CUDF problem and computes the best solution according to
a set of criteria.  It relies on a Integer Programming solver or a
Pseudo Boolean solver to achieve its task.  Mccs can use a wide set of
underlying solvers like Cplex, Gurobi, Lpsolver, Glpk, CbC, SCIP or WBO.")
    (license (list license:bsd-3 license:gpl3+
                   ;; With static-linking exception
                   license:lgpl2.1+))))

(define-public ocaml-opam-0install-cudf
  (package
    (name "ocaml5-opam-0install-cudf")
    (version "0.5.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml-opam/opam-0install-cudf")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12v1bgnxcxdylgxbsjlcr90rzwcp39rjlv191cy8g2s33nyxyi2c"))))

    (build-system dune-build-system)
    (propagated-inputs (list ocaml-cudf ocaml-0install-solver))
    (native-inputs (list ocaml-alcotest))
    (home-page "https://github.com/ocaml-opam/opam-0install-cudf")
    (synopsis "Opam solver using 0install backend using the CUDF interface")
    (description
     "Opam's default solver is designed to maintain a set of packages over time,
minimising disruption when installing new programs and finding a compromise
solution across all packages.  In many situations (e.g. CI, local roots or
duniverse builds) this is not necessary, and we can get a solution much faster
by using a different algorithm.  This package provides a generic solver library
which uses 0install's solver library.  The library uses the CUDF library in
order to interface with opam as it is the format common used to talk to all the
supported solvers.")
    (license license:isc)))

(define-public ocaml-base64
  (package
    (name "ocaml5-base64")
    (version "3.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/ocaml-base64")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1jq349jp663hq51a941afr2y4yyh34r19zsxla73ks9bywj4mm2q"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-alcotest ocaml-bos ocaml-rresult))
    (home-page "https://github.com/mirage/ocaml-base64")
    (synopsis "Base64 encoding for OCaml")
    (description
     "Base64 is a group of similar binary-to-text encoding schemes
that represent binary data in an ASCII string format by translating it into a
radix-64 representation.  It is specified in RFC 4648.")
    (license license:isc)))

(define-public ocaml-dose3
  (package
    (name "ocaml5-dose3")
    (version "7.0.0")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://gitlab.com/irill/dose3")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0hcjh68svicap7j9bghgkp49xa12qhxa1pygmrgc9qwm0m4dhirb"))))
    (build-system dune-build-system)
    (arguments `(#:package "dose3"))
    (propagated-inputs (list ocaml-extlib
                             ocaml-base64
                             ocaml-cudf
                             ocaml-graph
                             ocaml-re
                             ocaml-stdlib-shims))
    (native-inputs (list ocaml-ounit))
    (home-page "https://www.mancoosi.org/software/")
    (synopsis "Package distribution management framework")
    (description "Dose3 is a framework made of several OCaml libraries for
managing distribution packages and their dependencies.  Though not tied to
any particular distribution, dose3 constitutes a pool of libraries which
enable analyzing packages coming from various distributions.  Besides basic
functionalities for querying and setting package properties, dose3 also
implements algorithms for solving more complex problems such as monitoring
package evolutions, correct and complete dependency resolution and
repository-wide uninstallability checks.")
    ;; with static-linking exception
    (license license:lgpl2.1+)))

(define-public ocaml-sha
  (package
    (name "ocaml5-sha")
    (version "1.15.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/djs55/ocaml-sha")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fpvfa522zx0rb5n7y3agklp4acpwbr430zg4qmfx1vwsxyx44mc"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-stdlib-shims ocaml-odoc))
    (native-inputs (list ocaml-ounit2))
    (home-page "https://github.com/djs55/ocaml-sha")
    (synopsis "OCaml binding to the SHA cryptographic functions")
    (description
     "This is the binding for SHA interface code in OCaml, offering the same
interface as the MD5 digest included in the OCaml standard library.  It
currently provides SHA1, SHA256 and SHA512 hash functions.")
    (license license:isc)))

(define-public ocaml-patch
  (package
    (name "ocaml5-patch")
    (version "v3.0.0")
    (build-system dune-build-system)
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hannesm/patch")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fpxkc84g98ar321dl1fzr4cqbz990acj03n80pwg9y62x9mx2aq"))))
    (arguments
     `(#:tests? #f))
    (home-page "https://github.com/hannesm/patch")
    (synopsis "Applies unified diffs in pure OCaml")
    (description
     "Applies unified diffs in pure OCaml.

The loosely specified diff file format is widely used for transmitting
differences of line-based information.  The motivating example is opam, which
is able to validate updates being cryptographically signed (e.g. conex) by
providing a unified diff.")
    (license license:isc)))

(define-public ocaml-swhid-core
  (package
    (name "ocaml5-swhid-core")
    (version "0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/OCamlPro/swhid_core")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0h3zndyk94lf2lakc3cb8b7a00jqh0y1m8xk6mg61gj2kdpdbfdq"))))
    (build-system dune-build-system)
    (properties `((upstream-name . "swhid_core")))
    (home-page "https://github.com/ocamlpro/swhid_core")
    (synopsis "OCaml library to work with swhids")
    (description
     "swhid_core is an OCaml library to work with Software Heritage persistent
identifiers (swhids).  This is the core library, for most use cases you should
use the swhid library instead.")
    (license license:isc)))

(define-public ocaml-spdx-licenses
  (package
    (name "ocaml5-spdx-licenses")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/kit-ty-kate/spdx_licenses")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "08vh9mfkq34f0l5ka94hhklc43kvz09wd04x1gkxkawn4786rf9z"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-alcotest))
    (properties `((upstream-name . "spdx_licenses")))
    (home-page "https://github.com/kit-ty-kate/spdx_licenses")
    (synopsis "Strict SPDX License Expression parser")
    (description
     "This package provides an up-to-date and strict SPDX License Expression
parser.  It implements the format described in:
https://spdx.github.io/spdx-spec/v2.3/SPDX-license-expressions/
See https://spdx.org/licenses/ for more details.")
    (license license:expat)))

;; Version shared by the ocaml-opam-core and opam-installer packages.
(define %opam-version "2.5.2")

(define ocaml-opam-core
  (package
    (name "ocaml5-opam-core")
    (version %opam-version)
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/opam")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0yva8w5mcfrmrwsscm596m60k75n659bdkl8qa2mhr23zlq7jzbx"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "opam-core"
       ;; tests are run with the opam package
       #:tests? #f
       #:phases (modify-phases %standard-phases
                  (add-before 'build 'pre-build
                    (lambda* (#:key inputs make-flags #:allow-other-keys)
                      (let ((bash (assoc-ref inputs "bash"))
                            (bwrap (search-input-file inputs "/bin/bwrap")))
                        (substitute* "src/core/opamSystem.ml"
                          (("\"/bin/sh\"")
                           (string-append "\"" bash "/bin/sh\""))
                          (("getconf")
                           (which "getconf")))))))))
    (propagated-inputs (list ocaml-graph
                             ocaml-re
                             ocaml-patch
                             ocaml-uutf
                             ocaml-swhid-core
                             ocaml-jsonm
                             ocaml-sha))
    (inputs (list bubblewrap))
    (home-page "https://opam.ocaml.org")
    (synopsis "Package manager for OCaml")
    (description
     "OPAM is a tool to manage OCaml packages.  It supports multiple
simultaneous compiler installations, flexible package constraints, and a
Git-friendly development workflow.")
    ;; The 'LICENSE' file waives some requirements compared to LGPLv2.1.
    (license license:lgpl2.1)))

(define ocaml-opam-format
  (package
    (inherit ocaml-opam-core)
    (name "ocaml5-opam-format")
    (inputs '())
    (propagated-inputs (list ocaml-opam-core ocaml-opam-file-format ocaml-re))
    (arguments
     `(#:package "opam-format"
       ;; tests are run with the opam package
       #:tests? #f
       #:phases %standard-phases))))

(define-public opam-installer
  (package
    (name "ocaml5-opam-installer")
    (version %opam-version)
    ;; opam has some library dependencies that in turn depend on
    ;; opam-installer (https://codeberg.org/guix/guix/issues/3588).  To break
    ;; the cycle, we build opam-installer from a version of the release that
    ;; vendors all dependencies. Then the remaining opam packages can be built
    ;; in the usual way from git sources.
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://github.com/ocaml/opam/releases/download/"
                           version "/opam-full-" version ".tar.gz"))
       (sha256
        (base32 "1hsmhmnl97bry1gqfjpzid0wkphbpixqr6v7bmmys6bzaq4khqmk"))))
    (build-system gnu-build-system)
    (arguments
     (list
      ;; Tests depend on the full opam package.
      #:tests? #f
      #:configure-flags
      #~'("--with-vendored-deps")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'fix-shell-path
            (lambda _
              (let ((sh (which "sh")))
                (substitute* "configure"
                  (("/bin/sh") sh)))))
          ;; The Makefile builds both opam and opam-installer, but we
          ;; only want the latter.
          (replace 'install
            (lambda _
              (define (install source dest-dir)
                (install-file source
                              (string-append #$output "/" dest-dir)))
              (install "opam-installer" "bin")
              (install "_build/default/doc/man/opam-installer.1"
                       "share/man/man1"))))))
    (native-inputs (list ocaml))
    (home-page "https://opam.ocaml.org")
    (synopsis "Tool for installing OCaml packages")
    (description
     "@var{opam-installer} is a tool for installing OCaml packages
based on @code{.install} files defined by the OPAM package manager.  It is
useful for installing OCaml packages without requiring the entirety of
OPAM.")
    (properties `((ocaml5.0-variant unquote
                                    (delay opam-installer))))
    ;; The 'LICENSE' file waives some requirements compared to LGPLv2.1.
    (license license:lgpl2.1)))

(define ocaml-opam-repository
  (package
    (inherit ocaml-opam-core)
    (name "ocaml5-opam-repository")
    (inputs '())
    (propagated-inputs (list ocaml-opam-format))
    (arguments
     `(#:package "opam-repository"
       ;; tests are run with the opam package
       #:tests? #f
       #:phases %standard-phases))))

(define ocaml-opam-state
  (package
    (inherit ocaml-opam-core)
    (name "ocaml5-opam-state")
    (arguments
     `(#:package "opam-state"
       ;; tests are run with the opam package
       #:tests? #f
       #:phases (modify-phases %standard-phases
                  (add-before 'build 'pre-build
                    (lambda* (#:key inputs make-flags #:allow-other-keys)
                      (let ((bwrap (search-input-file inputs "/bin/bwrap")))
                        ;; Use bwrap from the store directly.
                        (substitute* "src/state/shellscripts/bwrap.sh"
                          (("-v bwrap")
                           (string-append "-v " bwrap))
                          (("exec bwrap")
                           (string-append "exec " bwrap))
                          ;; Mount /gnu and /run/current-system in the
                          ;; isolated environment when building with opam.
                          ;; This is necessary for packages to find external
                          ;; dependencies, such as a C compiler, make, etc...
                          (("^add_sys_mounts /usr")
                           (string-append "add_sys_mounts "
                                          (%store-directory)
                                          " /run/current-system /usr")))))))))
    (inputs (list bubblewrap ocaml-spdx-licenses))
    (propagated-inputs (list ocaml-opam-repository))))

(define ocaml-opam-solver
  (package
    (inherit ocaml-opam-core)
    (name "ocaml5-opam-solver")
    (inputs '())
    (propagated-inputs (list ocaml-opam-format ocaml-mccs
                             ocaml-opam-0install-cudf ocaml-dose3))
    (arguments
     `(#:package "opam-solver"
       ;; tests are run with the opam package
       #:tests? #f
       #:phases %standard-phases))))

(define ocaml-opam-client
  (package
    (inherit ocaml-opam-core)
    (name "ocaml5-opam-client")
    (arguments
     `(#:package "opam-client"
       ;; tests are run with the opam package
       #:tests? #f
       #:phases (modify-phases %standard-phases
                  (add-before 'build 'pre-build
                    (lambda* (#:key inputs make-flags #:allow-other-keys)
                      (let ((bwrap (search-input-file inputs "/bin/bwrap")))
                        (substitute* "src/client/opamInitDefaults.ml"
                          (("\"bwrap\"")
                           (string-append "\"" bwrap "\"")))))))))
    (inputs (list bubblewrap))
    (propagated-inputs (list ocaml-base64
                             ocaml-opam-repository
                             ocaml-opam-solver
                             ocaml-opam-state
                             ocaml-re
                             ocaml-spdx-licenses))))

(define-public opam
  (package
    (inherit ocaml-opam-core)
    (name "ocaml5-opam")
    (build-system dune-build-system)
    (arguments
     `(#:package "opam"
       #:phases (modify-phases %standard-phases
                  (add-before 'check 'prepare-checks
                    (lambda* (#:key inputs #:allow-other-keys)
                      ;; Opam tests need to run an isolated environment from a writable
                      ;; home directory.
                      (mkdir-p "test-home")
                      (setenv "HOME"
                              (string-append (getcwd) "/test-home"))
                      (with-output-to-file (string-append (getcwd)
                                            "/test-home/.gitconfig")
                        (lambda _
                          (display "[user]
email = guix@localhost.none
name = Guix Builder

[protocol \"file\"]
allow = always")
                          (newline)))

                      ;; Opam tests require data from opam-repository. Instead
                      ;; of downloading them with wget from the guix
                      ;; environment, copy the content to the expected
                      ;; directory.
                      (substitute* "tests/reftests/dune.inc"
                        (("tar -C.*opam-archive-([0-9a-f]*)[^)]*" _ commit)
                         (string-append "rmdir %{targets}) (run cp -r "
                          (begin
                            ;; When updating opam, uncomment the following
                            ;; call.  It will list "opam-repo" commit-ish
                            ;; required to run tests (see native-inputs
                            ;; below).  Remove versions that are no longer
                            ;; required, and add new ones if necessary.
                            ;;
                            ;; (pk commit)
                            (assoc-ref inputs
                                       (string-append "opam-repo-" commit)))
                          "/ %{targets}) (run chmod +w -R %{targets}"))
                        (("wget[^)]*")
                         "touch %{targets}")

                        ;; Selectively disable a fraction of opam's "reftests"
                        ;; (CRAM-style regression tests). Most of these tests
                        ;; make assumptions about the build environment that
                        ;; don't hold for Guix.

                        ;; Test tries to clone a git repository from inside
                        ;; bwrap
                        (("diff upgrade-format.test upgrade-format.out")
                         "run true")
                        ;; Test tries to figure out which distro this is, and
                        ;; it doesn't know Guix
                        (("diff pin.unix.test pin.unix.out")
                         "run true")
                        ;; A variable expansion fails.
                        (("diff opamroot-versions.test opamroot-versions.out")
                         "run true")
                        ;; The repository we replaced is probably not as
                        ;; expected
                        (("diff opamrt-big-upgrade.test opamrt-big-upgrade.out")
                         "run true")
                        ;; Disable a failing test because of missing sandboxing
                        ;; functionality
                        (("diff init.test init.out")
                         "run true")
                        ;; These tests try to normalize output to exclude
                        ;; version strings, but this seems to break some
                        ;; output assertions if $BASEDIR happens to include
                        ;; the version.
                        (("diff cli-versioning.test cli-versioning.out")
                         "run true")
                        (("diff hooks-variables.test hooks-variables.out")
                         "run true")
                        ;; Fails on noisy git output.
                        (("diff action-disk.test action-disk.out")
                         "run true")
                        ;; Requires network access.
                        (("diff download.test download.out")
                         "run true")
                        (("diff swhid.unix.test swhid.unix.out")
                         "run true")
                        ;; Depends on 3rd-party git repos.
                        (("diff lock.test lock.out")
                         "run true"))

                      (substitute* "tests/reftests/dune"
                        ;; Because of our changes to the previous file, we
                        ;; cannot check it can be regenerated
                        (("diff dune.inc dune.inc.gen")
                         "run true"))
                      ;; Ensure we can run the generated build.sh (no /bin/sh)
                      (substitute* '("tests/reftests/legacy-local.test"
                                     "tests/reftests/legacy-git.test")
                        (("#! ?/bin/sh")
                         (string-append "#!"
                                        (search-input-file inputs "/bin/sh"))))
                      (substitute* "tests/reftests/testing-env"
                        (("OPAMSTRICT=1")
                         (string-append "OPAMSTRICT=1\nLIBRARY_PATH="
                                        (assoc-ref inputs "libc") "/lib"))))))))

    (native-inputs (let ((opam-repo (lambda (commit hash)
                                      (origin
                                        (method git-fetch)
                                        (uri (git-reference (url
                                                             "https://github.com/ocaml/opam-repository")
                                                            (commit commit)))
                                        (file-name (git-file-name "opam-repo"
                                                                  commit))
                                        (sha256 (base32 hash))))))
                     `(("dune" ,dune)

                       ;; For tests.
                       ("git" ,git-minimal/pinned)
                       ("openssl" ,openssl)
                       ("python" ,python-wrapper)
                       ("rsync" ,rsync)
                       ("unzip" ,unzip)
                       ("which" ,which)
                       ("xxd" ,xxd)

                       ;; Data for tests
                       ("opam-repo-0070613707" ,(opam-repo
                                                 "00706137074d536d2019d2d222fbe1bea929deda"
                                                 "1gv1vvmfscj7wirfv6qncp8pf81wygnpzjwd0lyqcxm7g8r8lb4w"))
                       ("opam-repo-009e00fa" ,(opam-repo
                                               "009e00fa86300d11c311309a2544e5c6c3eb8de2"
                                               "1wwy0rwrsjf4q10j1rh1dazk32fbzhzy6f7zl6qmndidx9b1bq7w"))
                       ("opam-repo-11ea1cb" ,(opam-repo
                                              "11ea1cb6f2418b1f8a6679e4422771a04c9c3655"
                                              "1s4p0wfn3bx97yvm8xvj3yhzv2pz0jwml68g2ybv37hj9mpbrsq0"))
                       ("opam-repo-143dd2a2f59f5befbf3cb90bb2667f911737fbf8" ,
                        (opam-repo "143dd2a2f59f5befbf3cb90bb2667f911737fbf8"
                         "1kliiy9n2j8myxhbz1brq6yingfy0si1bmv15j1hbnbpyi3bavr9"))
                       ("opam-repo-297366c" ,(opam-repo
                                              "297366cd01c3aaf29b967bf0b34ccc7989d4d5b3"
                                              "1ysg69gys37nc2cxivs2ikh6xp0gj85if4rcrr874mqb9z12dm0j"))
                       ("opam-repo-3235916" ,(opam-repo
                                              "3235916a162a59d7c82dac3fe24214975d48f1aa"
                                              "1yf73rv2n740a4s9g7a9k4j91b4k7al88nwnw9cdw0k2ncbmr486"))
                       ("opam-repo-7090735c" ,(opam-repo
                                               "7090735c9d1dd2dc481c4128c5ef4d3667238f15"
                                               "1bccsgjhlp64lmvfjfn6viywf3x73ji75myg9ssf1ij1fkmabn0z"))
                       ("opam-repo-7371c1d9" ,(opam-repo
                                               "7371c1d9c53000840fb9a6d8ec13d87ffaa98401"
                                               "0lmy3rmp5liyp2dsx4s90rjdwc012947ig2fz6y97s3pmwsbf9g8"))
                       ("opam-repo-a5d7cdc0" ,(opam-repo
                                               "a5d7cdc0c91452b0aef4fa71c331ee5237f6dddd"
                                               "0z7kawqisy07088p5xjxwpvmvzlbj1d9cgdipsj90yx7nc5qh369"))
                       ("opam-repo-ad4dd344" ,(opam-repo
                                               "ad4dd344fe5cd1cab49ced49d6758a9844549fb4"
                                               "1a1qj47kj8xjdnc4zc50ijrix1kym1n7k20n3viki80a7518baw8"))
                       ("opam-repo-c1842d168d" ,(opam-repo
                                                 "c1842d168de956caf06d7ac8588e65020d7594d8"
                                                 "142y1ac7sprygyh91shcp0zcyfxjjkshi9g44qgg4rx60rbsbhai"))
                       ("opam-repo-c1ba97dafe95c865d37ad4d88f6e57c9ffbe7f0a" ,
                        (opam-repo "c1ba97dafe95c865d37ad4d88f6e57c9ffbe7f0a"
                         "0sllm110dvs3w1k7qhias5y8v6ikkk2knw97v1fk9lnw4lq45gv6"))
                       ("opam-repo-de897adf36c4230dfea812f40c98223b31c4521a" ,
                        (opam-repo "de897adf36c4230dfea812f40c98223b31c4521a"
                         "1m18x9gcwnbar8yv9sbfz8a3qpw412fp9cf4d6fb7syn0p0h96jw"))
                       ("opam-repo-f372039d" ,(opam-repo
                                               "f372039db86a970ef3e662adbfe0d4f5cd980701"
                                               "0ld7fcry6ss6fmrpswvr6bikgx299w97h0gwrjjh7kd7rydsjdws")))))
    (inputs (list ocaml-opam-client))))

(define-public ocaml-opam-monorepo
  (package
    (name "ocaml5-opam-monorepo")
    (version "0.4.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tarides/opam-monorepo/")
             (commit version)))
       (file-name name)
       (sha256
        (base32 "0nani7qhp54i6mhz8gxk9nzl15bz237qbqb0mc9jhb1016xwbvj3"))))
    (build-system dune-build-system)
    (arguments
     ;; TODO: Too many tests require a fully initialized opam, disabling them
     ;; would be a huge pain.  "Mocking" opam init is difficult because it
     ;; requires networking access.
     '(#:tests? #f))
    ;; TODO: not entirely clear if these should be native, test cross-building
    (native-inputs (list ocaml-odoc pkg-config))
    (home-page "https://github.com/tarides/opam-monorepo")
    (synopsis "Assemble and manage fully vendored Dune repositories")
    (description
     "The opam monorepo plugin provides a convenient interface to bridge the
opam package manager with having a local copy of all the source code required
to build a project using the dune build tool.")
    (license license:isc)))

(define-public ocaml-pprint
  (package
    (name "ocaml5-pprint")
    (version "20220103")
    (home-page "https://github.com/fpottier/pprint")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09y6nwnjldifm47406q1r9987njlk77g4ifqg6qs54dckhr64vax"))))
    (build-system dune-build-system)
    (synopsis "OCaml pretty-printing combinator library and rendering
engine")
    (description
     "This OCaml library offers a set of combinators for building
so-called documents as well as an efficient engine for converting documents to
a textual, fixed-width format.  The engine takes care of indentation and line
breaks, while respecting the constraints imposed by the structure of the
document and by the text width.")
    (license license:lgpl2.0)))

(define-public ocaml-unionfind
  (package
    (name "ocaml5-unionfind")
    (version "20250818")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.inria.fr/fpottier/unionfind")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1nlwlbiyfcjqlhw3nmmqpyrzxg791v6bqklxkfvm7g69dz3xdzdb"))))
    (build-system dune-build-system)
    (arguments
     (list
      ;The test allocates an Array that is too large for OCaml when on a
      ;; 32-bit architecture.
      #:tests? (target-64bit?)))
    (home-page "https://gitlab.inria.fr/fpottier/unionFind")
    (synopsis "Union-find data structure")
    (description
     "This package provides two union-find data structure implementations for OCaml.
Both implementations are based on disjoint sets forests, with path compression
and linking-by-rank, so as to guarantee good asymptotic complexity: every
operation requires a quasi-constant number of accesses to the store.")
    ;; Version 2 only, with linking exception.
    (license license:lgpl2.0)))

(define-public ocaml-syntax-shims
  (package
    (name "ocaml5-syntax-shims")
    (version "1.0.0")
    (home-page "https://github.com/ocaml-ppx/ocaml-syntax-shims")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0l1i8z95qgb0lxlrv3yb5nkp391hqsiyi4r91p12k3xmggqixagf"))))
    (build-system dune-build-system)
    (properties `((upstream-name . "ocaml-syntax-shims")))
    (synopsis "Backport of new OCaml syntax to older compilers")
    (description
     "This package backports new language features such as @code{let+} to older
OCaml compilers.")
    (license license:expat)))

(define-public ocaml-bigstringaf
  (package
    (name "ocaml5-bigstringaf")
    (version "0.9.0")
    (home-page "https://github.com/inhabitedtype/bigstringaf")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "188j9awxg99vrp2l3rqfmdxdazq5xrjmg1wf62vfqsks9sff6wqx"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-bigarray-compat))
    (native-inputs (list ocaml-alcotest pkg-config))
    (synopsis "Bigstring intrinsics and fast blits based on memcpy/memmove")
    (description
     "The OCaml compiler has a bunch of intrinsics for Bigstrings, but they're
not widely-known, sometimes misused, and so programs that use Bigstrings are
slower than they have to be.  And even if a library got that part right and
exposed the intrinsics properly, the compiler doesn't have any fast blits
between Bigstrings and other string-like types.  @code{bigstringaf} provides
these missing pieces.")
    (license license:bsd-3)))

(define-public ocaml-pcre
  (package
    (name "ocaml5-pcre")
    (version "8.0.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mmottl/pcre-ocaml")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13i57fyrk9a782xpfz04ah5gpn4y1h803n682gzvkhz76yna8h9p"))))
    (build-system dune-build-system)
    (propagated-inputs (list dune-configurator pcre))
    (native-inputs `(("pcre:bin" ,pcre "bin")
                     ("ocaml-ounit2" ,ocaml-ounit2)))
    (home-page "https://mmottl.github.io/pcre-ocaml")
    (synopsis "Bindings to the Perl Compatibility Regular Expressions library")
    (description
     "Pcre-ocaml offers library functions for string pattern matching and
substitution, similar to the functionality offered by the Perl language.")
    ;; With static linking exception
    (license license:lgpl2.1+)))

(define-public ocaml-cstruct
  (package
    (name "ocaml5-cstruct")
    (version "6.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/ocaml-cstruct")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dpbirs6lzp0bclr3wcw407jjspll7iy66z18zks3mjccvlxd21w"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "cstruct"))
    (propagated-inputs (list ocaml-bigarray-compat))
    (native-inputs (list ocaml-alcotest))
    (home-page "https://github.com/mirage/ocaml-cstruct")
    (synopsis "Accesses C structures via a camlp4 extension")
    (description
     "Cstruct is a library and syntax extension to make it easier
to access C-like structures directly from OCaml.  It supports both reading and
writing to these structures, and they are accessed via the Bigarray module.")
    (license license:isc)))

(define-public ocaml-ppx-cstruct
  (package
    (inherit ocaml-cstruct)
    (name "ocaml5-ppx-cstruct")
    (properties `((upstream-name . "ppx_cstruct")))
    (arguments
     '(#:package "ppx_cstruct"
       ;; requires deprecated package ocaml-migrate-parsetree.
       #:tests? #f))
    (propagated-inputs (modify-inputs (package-propagated-inputs ocaml-cstruct)
                         (append ocaml-cstruct ocaml-ppxlib ocaml-sexplib)))))

(define-public ocaml-integers
  (package
    (name "ocaml5-integers")
    (version "0.7.0")
    (home-page "https://github.com/yallop/ocaml-integers")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                     (url home-page)
                     (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0c0bmy53ag6504kih0cvnp4yf7mbcimb18m1mgs592ffb0zj1rff"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-stdlib-shims))
    (synopsis "Various signed and unsigned integer types for OCaml")
    (description "This library provides a number of 8-, 16-, 32- and 64-bit
signed and unsigned integer types, together with aliases such as long and
size_t whose sizes depend on the host platform.")
    (license license:expat)))

(define-public ocaml-ctypes
  (package
   (name "ocaml5-ctypes")
   (version "0.24.0")
   (home-page "https://github.com/yallop/ocaml-ctypes")
   (source (origin
             (method git-fetch)
             (uri (git-reference
                    (url home-page)
                    (commit version)))
             (file-name (git-file-name name version))
             (sha256
              (base32
               "03vhmh692sakfklk0bxa3f5x30092c1mapy28v46jnhjygxn8njs"))))
   (build-system dune-build-system)
   (propagated-inputs (list ocaml-bigarray-compat ocaml-integers))
   (native-inputs (list pkg-config ocaml-ounit2 ocaml-lwt))
   (inputs (list libffi))
   (synopsis "Combinators for binding to C libraries without writing any C")
   (description "Ctypes is a library for binding to C libraries using pure
OCaml.  The primary aim is to make writing C extensions as straightforward as
possible.  The core of ctypes is a set of combinators for describing the
structure of C types -- numeric types, arrays, pointers, structs, unions and
functions.  You can use these combinators to describe the types of the
functions that you want to call, then bind directly to those functions -- all
without writing or generating any C!")
   (license license:expat)))

(define-public ocaml-domain-name
  (package
    (name "ocaml5-domain-name")
    (version "0.4.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hannesm/domain-name/")
             (commit (string-append "v" version))))
       (file-name name)
       (sha256
        (base32 "1a669zz1pc7sqbi1c13jsnp8algcph2b8gr5fjrjhyh3p232770k"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-alcotest))
    (home-page "https://github.com/hannesm/domain-name")
    (synopsis "RFC 1035 Internet domain name data structure and parser")
    (description
     "Parses and constructs RFC compliant domain names.  The invariants on the
length of domain names are preserved throughout the module.")
    (license license:isc)))

(define-public ocaml-ppx-let
  (package
    (name "ocaml5-ppx-let")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_let" version
      "0q84b60y8v6yf7xpkpz3d2g8yyzbw2d3x037ndcl990c8z8vll73"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib ocaml-ppx-here))
    (properties `((upstream-name . "ppx_let")))
    (home-page "https://github.com/janestreet/ppx_let")
    (synopsis "Monadic let-bindings")
    (description "A ppx rewriter for monadic and applicative let bindings,
match expressions, and if expressions.")
    (license license:asl2.0)))

(define %ocaml-merlin-base
  (package
    (name "ocaml5-merlin-base")
    (version "5.7.1-504")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml/merlin")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qi0rfka66gsq6aq4n18xg872b58yn2n6yh6g11s1z0dwjqwgwj2"))))
    (build-system dune-build-system)
    (home-page "https://ocaml.github.io/merlin/")
    (synopsis "Code completion, typing, and navigation in Vim and Emacs")
    (description
     "Merlin is an assistant for editing OCaml code.  It aims to provide the features
available in modern IDEs: error reporting, auto completion, source browsing,
etc.")
    (license license:expat)))

(define-public ocaml-merlin-lib
  (package
    (inherit %ocaml-merlin-base)
    (name "ocaml5-merlin-lib")
    (arguments
     '(#:package "merlin-lib"))
    (propagated-inputs (list ocaml-alcotest ocaml-csexp ocaml-menhir))))

(define-public ocaml-index
  (package
    (inherit %ocaml-merlin-base)
    (name "ocaml5-index")
    (arguments
     '(#:package "ocaml-index"))
    (propagated-inputs (list ocaml-merlin-lib))
    (synopsis "Produces indicies for value occurrences in cmt files")
    (description
     "This package integrates with the build system to index a codebase and allow
tools such as Merlin to perform project-wide occurrences queries.")))

(define-public ocaml-dot-merlin-reader
  (package
    (inherit %ocaml-merlin-base)
    (name "ocaml5-dot-merlin-reader")
    (arguments
     '(#:package "dot-merlin-reader"))
    (propagated-inputs (list ocaml-merlin-lib))
    (synopsis "Reads config files for @code{ocaml-merlin}")
    (description "@code{ocaml-dot-merlin-reader} is an external reader for
@code{ocaml-merlin} configurations.")))

(define-public ocaml-merlin
  (package
    (inherit %ocaml-merlin-base)
    (name "ocaml5-merlin")
    (arguments
     `(#:package "merlin"
       #:phases (modify-phases %standard-phases
                  (replace 'check
                    (lambda* (#:key tests? #:allow-other-keys)
                      ;; Tests require a writable cache directory
                      (setenv "HOME" "/tmp")
                      (when tests?
                        (invoke "dune" "runtest" "-p"
                                "merlin,dot-merlin-reader")))))))
    (propagated-inputs (list ocaml-merlin-lib ocaml-yojson ocaml-index))
    (native-inputs (list ocaml-dot-merlin-reader ;required for tests
                         ocaml-ppxlib ocaml-mdx jq))
    (license license:expat)))

;; Base definition for a set of packages used only by ocaml-lsp, originally
;; via a submodule.
(define %ocaml-lev-base
  (let ((commit
         ;; Pin the repo to match the submodule.
         "9258b71a2880de89762bcfac0b281979a58a2aa6")
        (revision "0"))
    (package
      (name "ocaml5-lev-base")
      (version (git-version "0" revision commit))
      (home-page "https://github.com/rgrinberg/lev")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url home-page)
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1403dbbayq1sazvvrd64bda4civ4xwvagclq4fbf5nhraga57bc4"))
         (snippet
          #~(begin (use-modules (guix build utils))
                   (substitute* "lev/src/dune"
                     (("foreign_stubs")
                      (string-append "foreign_stubs "
                                     "(flags :standard "
                                     "-Wno-implicit-function-declaration)")))))))
      (build-system dune-build-system)
      ;; Tests seem to depend on an obsolete version of ppx_expect.
      (arguments '(#:tests? #f))
      (properties '((hidden? . #t)))
      (synopsis "OCaml Bindings to libev")
      (description
       "This package provides low-level bindings to libev, currently used only by
ocaml-lsp.")
      (license license:expat))))

(define-public ocaml-lev
  (package
    (inherit %ocaml-lev-base)
    (arguments '(#:package "lev"))
    (name "ocaml5-lev")
    (arguments
     (substitute-keyword-arguments (package-arguments %ocaml-lev-base)
       ((#:package _ #f) "lev")))
    (propagated-inputs (list ocaml-base
                             ocaml-odoc))))

(define-public ocaml-lev-fiber
  (package
    (inherit %ocaml-lev-base)
    (arguments '(#:package "lev-fiber"))
    (name "ocaml5-lev-fiber")
    (arguments
     (substitute-keyword-arguments (package-arguments %ocaml-lev-base)
       ((#:package _ #f) "lev-fiber")))
    (propagated-inputs (list ocaml-lev
                             ocaml-base
                             ocaml-odoc
                             ocaml-stdune
                             ocaml-fiber))
    (synopsis "Fiber interface for OCaml Bindings to libev")
    (description
     "This package provides a high-level 'fiber' interface for interacting with
libev.  This is currently used only by ocaml-lsp.")
))

(define-public ocaml-lev-fiber-csexp
  (package
    (inherit %ocaml-lev-base)
    (arguments '(#:package "lev-fiber-csexp"))
    (name "ocaml5-lev-csexp")
    (arguments
     (substitute-keyword-arguments (package-arguments %ocaml-lev-base)
       ((#:package _ #f) "lev-fiber-csexp")))
    (propagated-inputs (list ocaml-lev-fiber
                             ocaml-base
                             ocaml-csexp
                             ocaml-odoc
                             ocaml-stdune
                             ocaml-dune-dyn
                             ocaml-fiber))
    (synopsis "Csexp-based transport layer for Lev applications")
    (description
     "This package provides a Csexp-based transport layer for Lev clients and
servers.  This is currently used only by ocaml-lsp.")))

(define %ocaml-lsp-base
  (package
    (name "ocaml5-lsp-base")
    (version "1.26.0")
    (home-page "https://github.com/ocaml/ocaml-lsp")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (sha256
        (base32 "0s22w4zc0m5q5w73gpi7waai4hidsgbccylflfsnhdfqm27dmk83"))
       (snippet #~(begin (use-modules (guix build utils))
                         ;; ocaml-lsp tends to vendor snapshots of
                         ;; dependencies containing critical fixes before
                         ;; they're available in official releases. The
                         ;; snapshot of ocaml-odoc here is now older than the
                         ;; current release and can be omitted. Instead we
                         ;; instruct dune to resolve ocaml-odoc via its public
                         ;; package name, not the internal one.
                         (delete-file-recursively "vendor")
                         (substitute* "ocaml-lsp-server/src/dune"
                           (("odoc_parser") "odoc-parser"))

                         ;; Also replace submodules that have been extracted
                         ;; into guix packages (lev, lev-fiber,
                         ;; lev-fiber-csexp).
                         (delete-file-recursively "submodules")
                         (delete-file "ocaml-lsp-server/dune")
                         (substitute* '("lsp-fiber/src/dune"
                                        "ocaml-lsp-server/src/dune")
                           (("lev_fiber_csexp") "lev-fiber-csexp")
                           (("lev_fiber") "lev-fiber"))))))
    (build-system dune-build-system)
    (synopsis "LSP Server for OCaml")
    (description
     "This package implements an OCaml language server.")
    (license license:isc)))

(define-public ocaml-jsonrpc
  (package
    (inherit %ocaml-lsp-base)
    (name "ocaml5-jsonrpc")
    (arguments
     `(#:package "jsonrpc"
       ;; tests require network access (for node.js and yarn)
       #:tests? #f))
    (propagated-inputs (list ocaml-yojson ocaml-odoc))
    (synopsis "JSON-RPC protocol implementation")
    (description "This package implements the protocol described at
@url{https://www.jsonrpc.org/specification}.")))

(define-public ocaml-lsp
  (package
    (inherit %ocaml-lsp-base)
    (name "ocaml5-lsp")
    (arguments
     '(#:package "lsp"
       ;; tests require network access (for node.js and yarn)
       #:tests? #f))
    (propagated-inputs (list ocaml-jsonrpc ocaml-yojson))
    (native-inputs (list ocaml-ppx-yojson-conv-lib ocaml-uutf
                         ocaml-ocamlformat))
    (synopsis "LSP protocol implementation in OCaml")
    (description
     "This package implements the LSP protocol in OCaml.  It is designed to be as portable as
possible and does not make any assumptions about IO.")))

(define-public ocaml-lsp-server
  (package
    (inherit %ocaml-lsp-base)
    (name "ocaml5-lsp-server")
    (arguments
     '(#:package "ocaml-lsp-server"
       ;; tests require network access (for node.js and yarn)
       #:tests? #f))
    (propagated-inputs (list ocaml-dune-dyn
                             ocaml-dune-ordering
                             ocaml-dune-rpc
                             ocaml-stdune
                             ocaml-astring
                             ocaml-base
                             ocaml-camlp-streams
                             ocaml-dune-chrome-trace
                             ocaml-cinaps
                             ocaml-csexp
                             ocaml-dune-build-info
                             ocaml-fiber
                             ocaml-jsonrpc
                             ocaml-lev
                             ocaml-lev-fiber
                             ocaml-lev-fiber-csexp
                             ocaml-lsp
                             ocaml-merlin-lib
                             ocaml-odoc
                             ocaml-odoc-parser
                             ocaml-pp
                             ocaml-ppx-yojson-conv-lib
                             ocaml-re
                             ocaml-spawn
                             ocaml-uutf
                             ocaml-dune-xdg
                             ocaml-yojson
                             ocaml-dune-ocamlc-loc
                             ocaml-ocamlformat-rpc-lib))
    (properties `((upstream-name . "ocaml-lsp-server")))
    (synopsis "LSP Server for OCaml")
    (description "This package implements an OCaml language server.")))

(define-public ocaml-qcheck
  (package
    (name "ocaml5-qcheck")
    (version "0.27")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/c-cube/qcheck")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1f3183jqybg6f4fviij1hvj4cbj709jdh8x9a57ya3dgahamzw2i"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-alcotest ocaml-ounit ocaml-ppxlib))
    (native-inputs (list ocamlbuild))
    (home-page "https://github.com/c-cube/qcheck")
    (synopsis "QuickCheck-inspired property-based testing for OCaml")
    (description
     "This module checks invariants (properties of some types) over randomly
generated instances of the type.  It provides combinators for generating
instances and printing them.")
    (license license:lgpl3+)))

(define-public ocaml-qtest
  (package
    (name "ocaml5-qtest")
    (version "2.11.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/vincent-hugot/qtest/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "04ghjshh6104xyglm0db9kv90m62qla5f4bfrlndv6dsvgw3rdjl"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-ounit ocaml-qcheck))
    (home-page "https://github.com/vincent-hugot/qtest")
    (synopsis "Inline (Unit) Tests for OCaml")
    (description
     "Qtest extracts inline unit tests written using a special
syntax in comments.  Those tests are then run using the oUnit framework and the
qcheck library.  The possibilities range from trivial tests -- extremely simple
to use -- to sophisticated random generation of test cases.")
    (license license:lgpl3+)))

(define-public ocaml-trie
  (package
    (name "ocaml5-trie")
    (version "1.0.0")
    (home-page "https://github.com/kandu/trie/")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0s7p9swjqjsqddylmgid6cv263ggq7pmb734z4k84yfcrgb6kg4g"))))
    (build-system dune-build-system)
    (synopsis "Strict impure trie data structure")
    (description
     "This module implements a strict impure trie data structure for
OCaml.")
    (license license:expat)))

(define-public ocaml-afl-persistent
  (package
    (name "ocaml5-afl-persistent")
    (version "1.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/stedolan/ocaml-afl-persistent")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0f41ppjrmvh2c70n6c1s74k59l6zj3ihrawg7id5ivhfm9fhcjwj"))))
    (build-system dune-build-system)
    (home-page "https://github.com/stedolan/ocaml-afl-persistent")
    (synopsis "Allows use of afl-fuzz in 'persistent mode' for performance")
    (description
     "The afl-fuzz tool normally works by repeatedly forking the program being
tested.  Using this package, you can run afl-fuzz in 'persistent mode', which
avoids repeated forking and is much faster.")
    (license license:expat)))

(define-public ocaml-reactivedata
  (package
    (name "ocaml5-reactivedata")
    (version "0.3")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/ocsigen/reactiveData")
                    (commit version)))
              (file-name (git-file-name name version))
              (sha256
               (base32
                "0gmpfnw08c7hx4bsgrgvp6w7pq2ghqxq3qd1cbdyscbg9n22jrca"))))
    (arguments
     `(#:tests? #f)) ;no tests
    (build-system dune-build-system)
    (properties `((upstream-name . "reactiveData")))
    (propagated-inputs
     (list ocaml-react))
    (home-page "https://github.com/ocsigen/reactiveData")
    ;; The upstream package cribs the exact synopsis and description of
    ;; ocaml-react but appears to be otherwise distinct.
    (synopsis "Declarative events and signals for OCaml")
    (description
     "reactiveData is an OCaml module for functional reactive programming (FRP).  It
provides support to program with time varying values: declarative events and
 signals.  React doesn't define any primitive event or signal, it lets the
client chooses the concrete timeline.")
    (license license:lgpl2.1+)))

(define-public ocaml-stringext
  (package
    (name "ocaml5-stringext")
    (version "1.6.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/rgrinberg/stringext")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1m09cmn3vrk3gdm60fb730qsygcfyxsyv7gl9xfzck08q1x2x9qx"))))
    (build-system dune-build-system)
    (native-inputs (list ocamlbuild ocaml-qtest))
    (home-page "https://github.com/rgrinberg/stringext")
    (synopsis "Extra string functions for OCaml")
    (description
     "Provides a single module named Stringext that provides a grab
bag of often used but missing string functions from the stdlib.  E.g, split,
full_split, cut, rcut, etc..")
    (license license:expat)))

(define-public ocaml-angstrom
  (package
    (name "ocaml5-angstrom")
    (version "0.15.0")
    (home-page "https://github.com/inhabitedtype/angstrom")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hmrkdcdlkwy7rxhngf3cv3sa61cznnd9p5lmqhx20664gx2ibrh"))))
    (build-system dune-build-system)
    (arguments
     ;; Only build the base angstrom package.
     '(#:package "angstrom"))
    (propagated-inputs (list ocaml-bigstringaf))
    (native-inputs (list ocaml-alcotest ocaml-ppx-let ocaml-syntax-shims))
    (synopsis "Parser combinators built for speed and memory-efficiency")
    (description
     "Angstrom is a parser-combinator library that makes it easy to write
efficient, expressive, and reusable parsers suitable for high-performance
applications.  It exposes monadic and applicative interfaces for composition,
and supports incremental input through buffered and unbuffered interfaces.
Both interfaces give the user total control over the blocking behavior of
their application, with the unbuffered interface enabling zero-copy IO.
Parsers are backtracking by default and support unbounded lookahead.")
    (license license:bsd-3)))

(define-public ocaml-macaddr
  (package
    (name "ocaml5-macaddr")
    (version "5.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/ocaml-ipaddr/")
             (commit (string-append "v" version))))
       (file-name name)
       (sha256
        (base32 "1zgwx0ms3l4k4dzwnkrwq4zzqjrddjsvqn66mbd0rm6aq1ib019d"))))
    (build-system dune-build-system)
    (arguments
     '(#:package "macaddr"))
    (propagated-inputs (list ocaml-cstruct ocaml-domain-name))
    (native-inputs (list ocaml-ounit2 ocaml-ppx-sexp-conv))
    (home-page "https://github.com/mirage/ocaml-ipaddr")
    (synopsis "OCaml library for manipulation of MAC address representations")
    (description
     "This library is for parsing and manipulating MAC addresses. Features include:
@itemize
@item MAC-48 (Ethernet) address support
@item @code{Macaddr} is a @code{Map.OrderedType}
@item All types have sexplib serializers/deserializers optionally via the
@code{Macaddr_sexp} library
@end itemize")
    (license license:isc)))

(define-public ocaml-ipaddr
  (package
    (name "ocaml5-ipaddr")
    (version "5.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/ocaml-ipaddr/")
             (commit (string-append "v" version))))
       (file-name name)
       (sha256
        (base32 "1zgwx0ms3l4k4dzwnkrwq4zzqjrddjsvqn66mbd0rm6aq1ib019d"))))
    (build-system dune-build-system)
    (arguments
     '(#:package "ipaddr"))
    (propagated-inputs (list ocaml-macaddr ocaml-domain-name))
    (native-inputs (list ocaml-ounit2 ocaml-ppx-sexp-conv))
    (home-page "https://github.com/mirage/ocaml-ipaddr")
    (synopsis "Manipulates IP address representations")
    (description
     "This library provides IP address types with serialization, supporting a wide
range of RFCs.")
    (license license:isc)))

(define-public ocaml-uri
  (package
    (name "ocaml5-uri")
    (version "4.2.0")
    (home-page "https://github.com/mirage/ocaml-uri")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bgkc66cq00mgnkz3i535srwzwc4cpdsv0mly5dzvvq33451xwf0"))))
    (build-system dune-build-system)
    (arguments
     '(#:package "uri"))
    (propagated-inputs (list ocaml-stringext ocaml-angstrom))
    (native-inputs (list ocaml-ounit ocaml-ppx-sexp-conv))
    (properties `((upstream-name . "uri")))
    (synopsis "RFC3986 URI/URL parsing library")
    (description
     "OCaml-uri is a library for parsing and unparsing RFC3986 URI strings.")
    (license license:isc)))

(define-public ocaml-calendar
  (package
    (name "ocaml5-calendar")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml-community/calendar")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jw8sdz1kl53fzdyxixd8ljfr25vvn4f2z4lspasqcj4ma5k6m7r"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-re ocaml-odoc ocaml-alcotest))
    (home-page "https://github.com/ocaml-community/calendar")
    (synopsis "OCaml library for handling dates and times")
    (description "This package provides types and operations over
dates and times.")
    ;; With linking exception.
    (license license:lgpl2.1+)))

(define-public ocaml-duration
  (package
    (name "ocaml5-duration")
    (version "0.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hannesm/duration/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0vvxi0ipxmdz1k4h501brvccniwf3wpc32djbccyyrzraiz7qkff"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-alcotest))
    (home-page "https://github.com/hannesm/duration")
    (synopsis "Conversions to various time units")
    (description
     "This package provides a duration in nanoseconds represented as an
unsigned 64 bit integer.  This has a range of up to 584 years.  Functions
provided check the input and raise on negative or out of bound input.")
    (license license:isc)))

(define-public ocaml-mdx
  (package
    (name "ocaml5-mdx")
    (version "2.5.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/realworldocaml/mdx")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1rhj00gsj1zz8yd99wkcpsgf0ym1fg940zk2jq29fysk4zd1g7m3"))))
    (build-system dune-build-system)
    (arguments
     `(#:phases (modify-phases %standard-phases
                  (add-after 'unpack 'fix-test-assertions
                    (lambda _
                      (let ((path-prefix "test/bin/mdx-test/misc/"))
                        ;; cmdliner changed the format and the tests fail
                        (substitute* (list (string-append path-prefix
                                            "no-such-file/test.expected")
                                           (string-append path-prefix
                                            "no-such-prelude/test.expected"))
                          (("`")
                           "'")
                          (("COMMAND")
                           "[COMMAND]")
                          (("\\.\\.\\.")
                           "…")))))
                  (add-after 'fix-test-assertions 'fix-egrep
                    (lambda _
                      ;; egrep is obsolescent; using grep -E
                      (substitute* "test/bin/mdx-test/expect/padding/test-case.md"
                        (("egrep")
                         "grep -E")))))))
    (propagated-inputs (list ocaml-fmt
                             ocaml-astring
                             ocaml-logs
                             ocaml-cmdliner
                             ocaml-re
                             ocaml-result
                             ocaml-odoc
                             ocaml-odoc-parser
                             ocaml-version))
    (native-inputs (list ocaml-cppo ocaml-lwt ocaml-alcotest))
    (home-page "https://github.com/realworldocaml/mdx")
    (synopsis "Executable code blocks inside markdown files")
    (description
     "@code{ocaml-mdx} executes code blocks inside markdown files.
There are (currently) two sub-commands, corresponding
to two modes of operations: pre-processing (@code{ocaml-mdx pp})
and tests (@code{ocaml-mdx test}]).

The pre-processor mode allows mixing documentation and code,
and to practice @dfn{literate programming} using markdown and OCaml.

The test mode ensures that shell scripts and OCaml fragments
in the documentation always stays up-to-date.

@code{ocaml-mdx} is released as two binaries called @code{ocaml-mdx} and
@code{mdx} which are the same, mdx being the deprecated name, kept for now for
compatibility.")
    (license license:isc)))

(define-public ocaml-gen
  (package
    (name "ocaml5-gen")
    (version "1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/c-cube/gen")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1z5nw5wljvcqp8q07h336bbvf9paynia0jsdh4486hlkbmr1ask1"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "gen"))
    (propagated-inputs (list ocaml-odoc ocaml-seq))
    (native-inputs (list ocaml-qtest ocaml-qcheck))
    (home-page "https://github.com/c-cube/gen/")
    (synopsis "Iterators for OCaml, both restartable and consumable")
    (description
     "This package implements restartable and consumable iterators for OCaml.")
    (license license:bsd-2)))

(define-public ocaml-grain-dypgen
  (package
    (name "ocaml5-grain-dypgen")
    (version "0.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/recoules/dypgen")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0d4yzvb1xpwvjj5n4vfpqhy6vjxyz0i6m2vh9vhjdwb164iv37bh"))))
    (build-system dune-build-system)
    (properties `((upstream-name . "dypgen")))
    (home-page "https://github.com/recoules/dypgen")
    (synopsis "Self-extensible parsers and lexers for OCaml")
    (description
     "This package provides a @acronym{GLR, generalized LR} parser generator
for OCaml.  It is able to generate self-extensible parsers (also called
adaptive parsers) as well as extensible lexers for the parsers it produces.")
    (license license:cecill-b)))

(define-public ocaml-bitstring
  (let ((commit
         ;; Restores correct compiler flags for recent versions of dune.
         "c74a424c43be6c500a8466d823221436bc79598f")
        (revision "0"))
    (package
      (name "ocaml5-bitstring")
      (version (git-version "5.0.2" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/xguerin/bitstring")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "128nhgd3cv7g8lvs6h9qg502ivbzcxr6xd0w6ln118ijrsk8nsda"))))
      (build-system dune-build-system)
      (propagated-inputs (list ocaml-stdlib-shims))
      (arguments
       `(#:package "bitstring"))
      (home-page "https://github.com/xguerin/bitstring")
      (synopsis "Bitstrings and bitstring matching for OCaml")
      (description
       "This library provides Erlang-style bitstrings for OCaml.  It can be used to
parse and generate binary formats, files and protocols.")
      (license license:isc))))

(define-public ocaml-ppx-bitstring
  (package
    (inherit ocaml-bitstring)
    (name "ocaml5-ppx-bitstring")
    (arguments
     `(#:package "ppx_bitstring"))
    (propagated-inputs (list ocaml-bitstring ocaml-ppxlib))
    (native-inputs (list ocaml-ounit))
    (properties `((upstream-name . "ppx_bitstring")))
    (synopsis "PPX extension for bitstrings and bitstring matching")
    (description
     "This package adds a syntax extension for generating and matching Erlang-style
bitstrings in OCaml.")))

(define-public ocaml-timed
  (package
    (name "ocaml5-timed")
    (version "1.1")
    (home-page "https://github.com/rlepigre/ocaml-timed")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url (string-append home-page ".git"))
             (commit version)))
       (sha256
        (base32 "1aqmkpjv5jk95lc2m3qyyrhw8ra7n9wj8pv3bfc83l737zv0hjn1"))
       (file-name (git-file-name name version))))
    (build-system dune-build-system)
    (synopsis "Timed references for imperative OCaml state")
    (description
     "This module provides an alternative type for references (or mutable cells)
supporting undo/redo operations.  An abstract notion of time is used to
capture the state of a reference at any given point so that it can be
restored.")
    (license license:expat)))

(define-public ocaml-sedlex
  (package
    (name "ocaml5-sedlex")
    (version "3.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocaml-community/sedlex")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "104h0v5qkgy847vyy43zhdrvbq38mhgm8b97qsfywwgcpsx6l8rn"))))
    (build-system dune-build-system)
    (arguments
     (list
      #:package "sedlex"
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'build 'copy-resources
            ;; These three files are needed by src/generator/data/dune,
            ;; but would be downloaded using curl at build time.
            (lambda* (#:key inputs #:allow-other-keys)
              (with-directory-excursion "src/generator/data"
                ;; Newer versions of dune emit an error if files it wants to
                ;; build already exist. Delete the dune file so dune doesn't
                ;; complain.
                (delete-file "dune")
                (for-each (lambda (file)
                            (copy-file (search-input-file inputs file)
                                       (basename file)))
                          '("share/ucd/extracted/DerivedGeneralCategory.txt"
                            "share/ucd/DerivedCoreProperties.txt"
                            "share/ucd/PropList.txt")))))
          (add-before 'build 'chmod
            (lambda _
              (for-each (lambda (file)
                          (chmod file #o644))
                        (find-files "." ".*")))))))
    (native-inputs (list ocaml-ppx-expect))
    (propagated-inputs (list ocaml-gen ocaml-ppxlib ocaml-uchar))
    (inputs (list ucd))
    (home-page "https://www.cduce.org/download.html#side")
    (synopsis "Lexer generator for Unicode")
    (description
     "sedlex is a lexer generator for OCaml.  It is similar to ocamllex, but
supports Unicode.  Unlike ocamllex, sedlex allows lexer specifications within
regular OCaml source files.  Lexing specific constructs are provided via a ppx
syntax extension.")
    (license license:expat)))

(define-public ocaml-curl
  (package
    (name "ocaml5-curl")
    (version "0.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ygrek/ocurl")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0a032aljqz798560d752p1vla6129cd9g1f00kvnif118ncls5kl"))))
    (build-system dune-build-system)
    (inputs (list curl ocaml-lwt))
    (home-page "https://github.com/ygrek/ocurl")
    (synopsis "OCaml bindings for libcurl")
    (description "This Client-side URL transfer library supports HTTP and a
multitude of other network protocols (FTP/SMTP/RTSP/etc).")
    (license license:isc)))

;; Upstream changed the package name to "curl" in v0.10.0.
(define-deprecated-package ocaml-ocurl ocaml-curl)

(define %js-of-ocaml-base
  (package
    (name "ocaml5-js-of-ocaml-base")
    (version "6.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ocsigen/js_of_ocaml")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0xsz4dj0gh2rpbixqdqwb78r10pj5c2gbiqfzpjz16l2g8fgqmp3"))))
    (build-system dune-build-system)
    (home-page "https://ocsigen.org/js_of_ocaml/")
    (synopsis "Compiler from OCaml bytecode to Javascript")
    (description
     "Js_of_ocaml is a compiler from OCaml bytecode to JavaScript.
It makes it possible to run pure OCaml programs in JavaScript environment like
browsers and Node.js.")
    ;; With static-linking exception
    (license license:lgpl2.1+)))

(define-public js-of-ocaml-compiler
  (package
    (inherit %js-of-ocaml-base)
    (name "ocaml5-js-of-ocaml-compiler")
    (arguments
     `(#:package "js_of_ocaml-compiler"
       #:tests? #f))
    (propagated-inputs (list ocaml-ppxlib
                             ocaml-menhir
                             ocaml-reactivedata
                             ocaml-cmdliner
                             ocaml-lwt
                             ocaml-sedlex
                             ocaml-re
                             ocaml-yojson))
    (native-inputs
     ;; for tests
     (list node-lts ocaml-ppx-expect ocaml-num))
    (properties `((upstream-name . "js_of_ocaml")))
    (home-page "https://ocsigen.org/js_of_ocaml/")
    (synopsis "Compiler from OCaml bytecode to Javascript (compiler core)")
    (license license:lgpl2.1+)))

(define-public js-of-ocaml
  (package
    (inherit %js-of-ocaml-base)
    (name "ocaml5-js-of-ocaml")
    (arguments
     `(#:package "js_of_ocaml"
       #:tests? #f))
    (propagated-inputs (list js-of-ocaml-compiler
                             ocaml-ppxlib
                             ocaml-uchar
                             ocaml-menhir
                             ocaml-reactivedata
                             ocaml-cmdliner
                             ocaml-lwt
                             ocaml-sedlex
                             ocaml-tyxml
                             ocaml-re
                             ocaml-uutf
                             ocaml-graphics
                             ocaml-yojson))
    (native-inputs
     ;; for tests
     (list node-lts ocaml-ppx-expect ocaml-num))
    (properties `((upstream-name . "js_of_ocaml")))
    (home-page "https://ocsigen.org/js_of_ocaml/")
    (license license:lgpl2.1+)))

(define-public ocaml-randomconv
  (package
    (name "ocaml5-randomconv")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/hannesm/randomconv")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "16bc0x2r2l7zrax7488a33lnnas86fcbiw5728s3hgbd8gyz32r8"))))
    (build-system dune-build-system)
    (home-page "https://github.com/hannesm/randomconv")
    (synopsis "Generates random native numbers in common types using
byte-vector inputs")
    (description "Given a generator for random byte vectors, this convenience
library converts the output into common number representations.")
    (license license:isc)))

(define-public ocaml-owl-base
  (package
    (name "ocaml5-owl-base")
    (version "1.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/owlbarn/owl")
              (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0j0cdz5mpsqp98v5ic7c71ka7nwph7c6wyd9rf1jnwq5jz5zlbp1"))))
    (build-system dune-build-system)
    (arguments `(#:package "owl-base"))
    (home-page "https://github.com/owlbarn/owl")
    (synopsis "Base library of the Owl package")
    (description
     "Owl is an OCaml numerical library.  It supports N-dimensional arrays,
dense and sparse matrix operations, linear algebra, regressions, fast Fourier
transforms, algorithmic differentiation, and other advanced mathematical and
statistical functions (such as Markov chain, or Monte Carlo methods).")
    (license license:expat)))

(define-public ocaml-npy
  (let ((commit "e37dddf5130b848d501fbef9fc7b6c49da542de3")
        (revision "0"))
    (package
      (name "ocaml5-npy")
      (version (git-version "0.0.9" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
                (url "https://github.com/LaurentMazare/npy-ocaml")
                (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1bxnq3w4f9b7bp0b8zwyv8s24d1c8bxlkg68v6chmlkxzfcis3l8"))))
      (build-system dune-build-system)
      (propagated-inputs (list camlzip))
      (native-inputs (list python-wrapper python-numpy))
      (home-page "https://github.com/LaurentMazare/npy-ocaml")
      (synopsis "Numpy file format support for OCaml")
      (description "This package is a simple implementation of version 1.0 of
the @uref{https://docs.scipy.org/doc/numpy-1.14.2/neps/npy-format.html, npy
format spec}.")
      (license license:asl2.0))))

(define-public ocaml-owl
  (package
    (inherit ocaml-owl-base)
    (name "ocaml5-owl")
    (arguments
     (substitute-keyword-arguments (package-arguments ocaml-owl-base)
       ((#:package _ #f) "owl")))
    (propagated-inputs (list openblas
                             ocaml-ctypes
                             dune-configurator
                             ocaml-owl-base
                             ocaml-npy))
    (native-inputs (list ocaml-alcotest ocaml-base))
    (synopsis "OCaml Scientific and Engineering Computing")))

(define-public ocaml-pecu
  (package
    (name "ocaml5-pecu")
    (version "0.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/pecu/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0k2l94q7yms2b1cs2727df9xwmydbi4jg0myiyx47ph372i5xdi8"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-fmt ocaml-alcotest ocaml-crowbar ocaml-astring))
    (home-page "https://github.com/mirage/pecu")
    (synopsis "Encoder/Decoder of Quoted-Printable (RFC2045 & RFC2047)")
    (description
     "This package provides a non-blocking encoder/decoder of Quoted-Printable
according to RFC2045 and RFC2047 (about encoded-word).  Useful to translate
contents of emails.")
    (license license:expat)))

(define-public ocaml-emile
  (package
    (name "ocaml5-emile")
    (version "1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/emile/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1gc442gncngwai2y0y5bb018mp5450rg0x0g1cgi384kp07mmn0z"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-angstrom
                             ocaml-ipaddr
                             ocaml-base64
                             ocaml-pecu
                             ocaml-bigstringaf
                             ocaml-uutf))
    (native-inputs (list ocaml-alcotest))
    (home-page "https://github.com/mirage/emile")
    (synopsis "RFC822 emaila address parser")
    (description
     "This package provides a parser of email addresses according to RFC822,
RFC2822, RFC5321 and RFC6532.  It handles UTF-8 email addresses and
encoded-word according to RFC2047.")
    (license license:expat)))

(define %ocaml-mirage-base
  (package
    (name "ocaml5-mirage-base")
    (version "4.3.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage/")
             (commit (string-append "v" version))))
       (file-name (git-file-name "mirage" version))
       (sha256
        (base32 "09mqbffrhnklbc50gaflkwb3h1xysqqiwb84a9q1phjl038pic6r"))))
    (build-system dune-build-system)
    (home-page "https://github.com/mirage/mirage")
    (synopsis "MirageOS library operating system")
    (description
     "Library operating system that constructs unikernels for secure,
high-performance network applications across a variety of cloud computing and
mobile platforms.  Code can be developed on a normal OS and then compiled into
a fully-standalone, specialised unikernel.")
    (license license:isc)))

(define-public ocaml-functoria-runtime
  (package
    (inherit %ocaml-mirage-base)
    (name "ocaml5-functoria-runtime")
    (arguments
     '(#:package "functoria-runtime"
       ;; some tests require opam, which needs network access.
       #:tests? #f))
    (propagated-inputs (list ocaml-cmdliner
                             ocaml-fmt
                             ocaml-logs
                             ocaml-bos
                             ocaml-ipaddr
                             ocaml-emile
                             ocaml-uri))
    (native-inputs (list ocaml-alcotest))
    (home-page "https://github.com/mirage/mirage")
    (synopsis "Runtime support library for functoria-generated code")
    (description
     "This is a runtime support library for MirageOS, a library operating system
that constructs unikernels.")))

(define-public ocaml-mirage-runtime
  (package
    (inherit %ocaml-mirage-base)
    (name "ocaml5-mirage-runtime")
    (build-system dune-build-system)
    (arguments
     '(#:package "mirage-runtime"
       ;; some tests require opam, which needs network access.
       #:tests? #f))
    (propagated-inputs (list ocaml-ipaddr ocaml-functoria-runtime ocaml-fmt
                             ocaml-logs ocaml-lwt))
    (native-inputs (list ocaml-alcotest))
    (home-page "https://github.com/mirage/mirage")
    (synopsis "Core runtime library used by all MirageOS unikernels")
    (description
     "This package provides a bundle of useful runtime functions for
applications built with MirageOS.")
    (license license:isc)))

(define-public ocaml-functoria
  (package
    (inherit %ocaml-mirage-base)
    (name "ocaml5-functoria")
    (arguments
     '(#:package "functoria"
       ;; some tests require opam, which needs network access.
       #:tests? #f))
    (propagated-inputs (list ocaml-cmdliner
                             ocaml-rresult
                             ocaml-result
                             ocaml-astring
                             ocaml-fmt
                             ocaml-logs
                             ocaml-bos
                             ocaml-fpath
                             ocaml-emile
                             ocaml-uri))
    (native-inputs (list ocaml-alcotest ocaml-functoria-runtime))
    (home-page "https://github.com/mirage/mirage")
    (synopsis "DSL to organize functor applications")
    (description
     "DSL to describe a set of modules and functors, their types and
how to apply them in order to produce a complete application.  The main use
case is Mirage.")
    (license license:isc)))

(define-public ocaml-mirage
  (package
    (inherit %ocaml-mirage-base)
    (name "ocaml5-mirage")
    (arguments
     '(#:package "mirage"
       ;; some tests require opam, which needs network access.
       #:tests? #f))
    (propagated-inputs (list ocaml-astring
                             ocaml-bos
                             ocaml-functoria
                             ocaml-ipaddr
                             ocaml-logs
                             ocaml-mirage-runtime
                             ocaml-opam-monorepo))
    (native-inputs (list ocaml-alcotest ocaml-fmt))
    (home-page "https://github.com/mirage/mirage")
    (synopsis "MirageOS library operating system")
    (description
     "Library operating system that constructs unikernels for secure,
high-performance network applications across a variety of cloud computing and
mobile platforms.  Code can be developed on a normal OS and then compiled into
a fully-standalone, specialised unikernel.")
    (license license:isc)))

(define-public ocaml-mirage-clock
  (package
    (name "ocaml5-mirage-clock")
    (version "4.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage-clock")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0rkara9i3dvnzrb8jl2vkx8hgamvxnksin67wmhbv9d4i758amjy"))))
    (build-system dune-build-system)
    (home-page "https://github.com/mirage/mirage-clock")
    (synopsis "Libraries and module types for portable clocks")
    (description
     "This library implements portable support for an operating system
timesource that is compatible with the MirageOS library interfaces.  It
implements an @code{MCLOCK} module that represents a monotonic timesource
since an arbitrary point, and @code{PCLOCK} which counts time since the Unix
epoch.")
    (license license:isc)))

(define-public ocaml-mirage-ptime
  (package
    (name "ocaml5-mirage-ptime")
    (version "5.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage-ptime")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0n88wfw5vz1fs9yxjpxagh8h09l4i1jdx289v5lsvabdbxg8g75b"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-ptime))
    (home-page "https://github.com/mirage/mirage-ptime")
    (synopsis "Libraries and module types for portable clocks")
    (description
     "This library implements portable support for an operating system timesource that
is compatible with the MirageOS library interfaces. It implements a POSIX
clock which counts time since the Unix epoch.")
    (license license:isc)))

(define-public ocaml-lwt-dllist
  (package
    (name "ocaml5-lwt-dllist")
    (version "1.1.0")
    (home-page "https://github.com/mirage/lwt-dllist")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "06pipk9wm9pl3d8g7dcms5n2l64bzlr5pim5khkczpp1aspv728j"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-lwt))
    (synopsis "Mutable doubly-linked list with Lwt iterators in OCaml")
    (description "This OCaml library provides an implementation of a mutable
doubly-linked list with Lwt iterators.")
    (license license:expat)))

(define-public ocaml-parse-argv
  (package
    (name "ocaml5-parse-argv")
    (version "0.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/parse-argv")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "16n18zik6vkfnhv8jaigr90fwp1ykg23p61aqchym0jil4i4yq01"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-astring))
    (native-inputs (list ocaml-ounit))
    (home-page "https://github.com/mirage/parse-argv")
    (synopsis "Process strings into sets of command-line arguments")
    (description "This library implements a simple argv parser.")
    (license license:isc)))

(define-public ocaml-mirage-bootvar-unix
  (package
    (name "ocaml5-mirage-bootvar-unix")
    (version "0.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage-bootvar-unix")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1vi13q0z5ffv5hf4q5lfvkia6j2s5520px0s2x4dbjgd52icizrz"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-lwt ocaml-parse-argv))
    (home-page "https://github.com/mirage/mirage-bootvar-unix")
    (synopsis "Unix implementation of MirageOS Bootvar interface")
    (description "Library for passing boot parameters from Solo5 to MirageOS.")
    (license license:isc)))

(define-public ocaml-io-page
  (package
    (name "ocaml5-io-page")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/io-page")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0lmvm1whdw5s7rvi7jnjzicrp2j919dkjl856jwyjlq38f7qn0zm"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-cstruct))
    (native-inputs (list pkg-config ocaml-ounit))
    (home-page "https://github.com/mirage/io-page")
    (synopsis "Support for efficient handling of I/O memory pages")
    (description
     "This library implements I/O memory pages that page-aligned, and wrapped
in the @code{Cstruct} library to avoid copying the data contained within the
page.")
    (license license:isc)))

(define-public ocaml-mirage-time
  (package
    (name "ocaml5-mirage-time")
    (version "3.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage-time")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09aafcdz8n8p5nyarw7sarl0ac1hfcq5xyzb2x968lk18192pdyy"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-lwt ocaml-duration))
    (home-page "https://github.com/mirage/mirage-time")
    (synopsis "Time operations for MirageOS")
    (description
     "Defines the signature for time-related operations for MirageOS.")
    (license license:isc)))

(define-public ocaml-mirage-xenstore
  (package
    (name "ocaml5-mirage-xenstore")
    (version "2.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/ocaml-xenstore")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1acld5gxmvnhl5iyyy5ancpm7fv9d6ns1x32krcmb62p2czd00ky"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-cstruct ocaml-ppx-cstruct ocaml-lwt))
    (native-inputs (list ocaml-ounit2))
    (home-page "https://github.com/mirage/ocaml-xenstore")
    (synopsis "Xenstore protocol in pure OCaml")
    (description "Xenstore, defined by the Xen project, is a protocol that
implements a database to map filenames to values.  This package provides
a client and server library for this protocol, as well as a server
implementation that runs under Unix with libxc, and another implementation
that runs on mirageOS.")
    ;; Has a linking exception, see LICENSE.md.
    (license license:lgpl2.1)))

(define-public ocaml-shared-memory-ring
  (package
    (name "ocaml5-shared-memory-ring")
    (version "3.1.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/shared-memory-ring")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "12cpbia39aifnd8rxpsra0lhssqj5qw0zygb5fd8kg58zy2clmrr"))))
    (build-system dune-build-system)
    (arguments
     '(#:package "shared-memory-ring"))
    (propagated-inputs (list ocaml-cstruct ocaml-ppx-cstruct ocaml-lwt-dllist
                             ocaml-mirage-profile))
    (native-inputs (list ocaml-ounit))
    (home-page "https://github.com/mirage/shared-memory-ring")
    (synopsis "Xen-style shared memory rings")
    (description
     "Libraries for creating shared memory producer/consumer rings.  The rings
follow the Xen ABI and may be used to create or implement Xen virtual
devices.")
    (license license:isc)))

(define-public ocaml-shared-memory-ring-lwt
  (package
    (inherit ocaml-shared-memory-ring)
    (name "ocaml5-shared-memory-ring-lwt")
    (arguments
     '(#:package "shared-memory-ring-lwt"))
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       ocaml-shared-memory-ring)
                         (append ocaml-shared-memory-ring)))
    (synopsis "LWT interface for Xen-style shared memory rings")))

(define-public ocaml-mirage-profile
  (package
    (name "ocaml5-mirage-profile")
    (version "0.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage-profile/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11p3ai8g993algds9mbg4xf3is0agqah127r69fb7rm35dryzq95"))))
    (build-system dune-build-system)
    (arguments
     '(#:package "mirage-profile"
       ;; depends on ocaml-mirage-profile-unix which would form a loop
       #:tests? #f))
    (propagated-inputs (list ocaml-cstruct ocaml-ocplib-endian ocaml-lwt
                             ocaml-mtime ocaml-ppx-cstruct))
    (native-inputs (list ocaml-ppx-cstruct))
    (home-page "https://github.com/mirage/mirage-profile")
    (synopsis "Collects Ocaml/Lwt profiling information in CTF format")
    (description
     "This package is used to trace execution of OCaml/Lwt programs (such as
Mirage unikernels) at the level of Lwt threads.  The traces can be viewed using
JavaScript or GTK viewers provided by mirage-trace-viewer or processed by
tools supporting the Common Trace Format.

When compiled against a normal version of Lwt, OCaml's cross-module inlining
will optimise these calls away, meaning there should be no overhead in the
non-profiling case.")
    (license license:bsd-2)))

(define-public ocaml-mirage-profile-unix
  (package
    (inherit ocaml-mirage-profile)
    (name "ocaml5-mirage-profile-unix")
    (arguments
     '(#:package "mirage-profile-unix"
       ;; TODO cyclic dependency with mirage-profile
       ;; It could be broken using package variants, if not for
       ;; propagated inputs leading to version conflicts.
       #:tests? #f))
    (propagated-inputs (modify-inputs (package-propagated-inputs
                                       ocaml-mirage-profile)
                         (append ocaml-mirage-profile)))))

(define-public ocaml-mirage-logs
  (package
    (name "ocaml5-mirage-logs")
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage-logs/")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1wv2hz1dj38jzc8nabin9p8im43ghy8f3crv7rf9szyyzyrdanp2"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-logs ocaml-ptime ocaml-mirage-clock
                             ocaml-mirage-profile ocaml-lwt))
    (native-inputs (list ocaml-alcotest))
    (home-page "https://github.com/mirage/mirage-logs")
    (synopsis
     "Reporter for the Logs library that writes to stderr with timestamps")
    (description
     "Uses a Mirage @code{CLOCK} to write timestamped log messages.  It can
also log only important messages to the console, while writing all received
messages to a ring buffer which is displayed if an exception occurs.  If
tracing is enabled (via mirage-profile), it also writes each log message to
the trace buffer.")
    (license license:isc)))

(define-public ocaml-optint
  (package
    (name "ocaml5-optint")
    (version "0.3.0")
    (home-page "https://github.com/mirage/optint")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1qj32bcw1in7s6raxdvbmjr3lvj99iwv98x1ar9cwxp4zf8ybfss"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-crowbar ocaml-monolith ocaml-fmt))
    (synopsis "Efficient integer types on 64-bit architectures for OCaml")
    (description
     "This OCaml library provides two new integer types, @code{Optint.t} and
@code{Int63.t}, which guarantee efficient representation on 64-bit
architectures and provide a best-effort boxed representation on 32-bit
architectures.")
    (license license:isc)))

(define-public ocaml-zarith
  (package
    (name "ocaml5-zarith")
    (version "1.14")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url "https://github.com/ocaml/Zarith")
              (commit (string-append "release-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "10fjr5ahxl7clikj17wfqj1c7yrvksc0vfzc52vfbwlcpw7c2jn5"))))
    (build-system ocaml-build-system)
    (propagated-inputs (list gmp))
    (arguments
     `(#:tests? #f                      ; no test target
       #:phases
       ,#~(modify-phases %standard-phases
            (replace 'configure
              ;; The ocaml-build-system hardcodes the -out argument, but this
              ;; ./configure script doesn't accept it.
              (lambda* (#:key configure-flags #:allow-other-keys)
                (apply invoke "./configure" configure-flags)))
            (add-after 'install 'move-stublibs
              (lambda* (#:key outputs #:allow-other-keys)
                (let* ((lib (string-append #$output "/lib/ocaml/site-lib"))
                       (stublibs (string-append lib "/stublibs"))
                       (dll (string-append lib "/zarith/dllzarith.so")))
                  (mkdir-p stublibs)
                  (rename-file dll (in-vicinity stublibs "dllzarith.so"))))))))
    (home-page "https://github.com/ocaml/Zarith")
    (synopsis "Arbitrary-precision integers")
    (description "Zarith implements arithmetic and logical operations over
arbitrary-precision integers.  It uses GMP to efficiently implement arithmetic
over big integers. Small integers are represented as Caml unboxed integers,
for speed and space economy.")
    ;; With static-linking exception
    (license license:lgpl2.0)))

(define-public ocaml-mirage-kv
  (package
    (name "ocaml5-mirage-kv")
    (version "6.1.1")
    (home-page "https://github.com/mirage/mirage-kv")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1i0q9023my6b2xy2jx65g52xywgi3fl0giixs744n9ryn83yrw7q"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-fmt ocaml-lwt ocaml-optint ocaml-ptime))
    (native-inputs (list ocaml-alcotest))
    (synopsis "MirageOS signatures for key/value devices")
    (description
     "mirage-kv provides the `Mirage_kv.RO` and `Mirage_kv.RW` signatures the
@code{MirageOS} key/value devices should implement.")
    (license license:isc)))

(define-public ocaml-mirage-kv-mem
  (package
    (name "ocaml5-mirage-kv-mem")
    (version "4.0.1")
    (home-page "https://github.com/mirage/mirage-kv-mem")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1bsqx7q54hjd5159pjp0mf5p2jm1kgjfw6r8xhzagl14kak5qhy4"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-mirage-ptime ocaml-mirage-kv ocaml-fmt
                             ocaml-ptime ocaml-optint))
    (native-inputs (list ocaml-alcotest))
    (synopsis "In-memory key value store for MirageOS")
    (description
     "This package implements the mirage-kv interface, but does not provide a
persistent data storage.  Use for testing or amnesia.")
    (license license:isc)))

(define-public ocaml-mirage-unix
  (package
    (name "ocaml5-mirage-unix")
    (version "5.0.1")
    (home-page "https://github.com/mirage/mirage-unix")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0sl1sj63m369zdfwh6dhc26msz7b6fxyzn5ha2p1xbgf38zrs7l9"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-lwt ocaml-duration ocaml-mirage-runtime))
    (synopsis "Unix core platform libraries for MirageOS")
    (description
     "This package provides the MirageOS `OS` library for Unix targets, which
handles the main loop and timers.")
    (license license:isc)))

(define-public ocaml-mirage-sleep
  (package
    (name "ocaml5-mirage-sleep")
    (version "4.1.0")
    (home-page "https://github.com/mirage/mirage-sleep")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "139jh41j5yxg8l98lfk6rh9qpxh57gc0wazlimzd81s6wqmi5v3p"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-lwt ocaml-duration))
    (synopsis "Sleep operation for MirageOS")
    (description "Mirage_sleep defines the single function `ns`, which is used
to sleep for a given amount of nanoseconds.")
    (license license:isc)))

(define-public ocaml-mirage-mtime
  (package
    (name "ocaml5-mirage-mtime")
    (version "5.2.0")
    (home-page "https://github.com/mirage/mirage-mtime")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0x1smji6hc5wjwky01d581vkil0c5b2kjqhw8s10rp262xsyhn24"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-mtime))
    (synopsis "Libraries and module types for a monotonic clock")
    (description "This library implements portable support for an operating
system timesource that is compatible with the
@url{https://mirageos.org,MirageOS} library interfaces.")
    (license license:isc)))

(define-public ocaml-mirage-metrics
  (package
    (name "ocaml5-mirage-metrics")
    (version "0.5.0")
    (home-page "https://github.com/mirage/metrics")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url home-page)
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "15k7ai5hn3xszhw3ivhqf2ff767sa91wbrqwyc7fvrc8k5vxndia"))))
    (build-system dune-build-system)
    (arguments
     (list
      #:package "metrics"))
    (propagated-inputs (list ocaml-fmt))
    (native-inputs (list ocaml-alcotest))
    (synopsis "Metrics infrastructure for OCaml")
    (description
     "Metrics provides a basic infrastructure to monitor and gather runtime metrics
for OCaml program.  Monitoring is performed on sources, indexed by tags,
allowing users to enable or disable at runtime the gathering of data-points.  As
disabled metric sources have a low runtime cost (only a closure allocation), the
library is designed to instrument production systems.  Metric reporting is
decoupled from monitoring and is handled by a custom reporter.  A few reporters
are (will be) provided by default.  Metrics is heavily inspired by
the Logs library.")
    (license license:isc)))

(define-public ocaml-mirage-metrics-lwt
  (package
    (inherit ocaml-mirage-metrics)
    (name "ocaml5-mirage-metrics-lwt")
    (arguments
     (list
      #:package "metrics-lwt"))
    (propagated-inputs (list ocaml-mirage-metrics ocaml-lwt ocaml-logs))
    (synopsis "Lwt backend for the Metrics library")
    (description
     "This library provides an LWT interface for the Metrics library.")))

(define-public ocaml-mirage-xen
  (package
    (name "ocaml5-mirage-xen")
    (version "9.0.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage-xen")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ml09hj637kdyrqla4g0yfqg3p5kpq1sd54rrnzh69vbq8636knb"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-cstruct
                             ocaml-lwt
                             ocaml-shared-memory-ring-lwt
                             ocaml-mirage-xenstore
                             ocaml-lwt-dllist
                             ocaml-io-page
                             ocaml-mirage-sleep
                             ocaml-mirage-metrics
                             ocaml-mirage-metrics-lwt
                             ocaml-mirage-runtime
                             ocaml-logs
                             ocaml-fmt
                             ocaml-bheap
                             ocaml-duration))
    (home-page "https://github.com/mirage/mirage-xen")
    (synopsis "Xen core platform libraries for MirageOS")
    (description
     "MirageOS OS library for Xen targets, which handles the main
loop and timers.  It also provides the low level C startup code and C stubs
required by the OCaml code.")
    (license license:isc)))

(define-public ocaml-bechamel
  (package
    (name "ocaml5-bechamel")
    (version "0.5.0")
    (home-page "https://github.com/mirage/bechamel")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
              (url home-page)
              (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "18zvd220dfrh239mnb6wwh5c8qwd9mymq4rgm89y52ym139gqg39"))))
    (build-system dune-build-system)
    (arguments `(#:package "bechamel"))
    (native-inputs (list ocaml-alcotest))
    (propagated-inputs (list ocaml-fmt))
    (synopsis "Yet Another Benchmark in OCaml")
    (description
     "Bechamel is a simple micro-benchmarking framework to record various
metrics for a small function, such as monotonic clock time or memory
allocations.")
    (license license:expat)))

(define-public ocaml-eqaf
  (package
    (name "ocaml5-eqaf")
    (version "0.10")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/eqaf")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pwj69j0nrmshngxa9xilj8k0v17r72jjsx8ch92npnhgfi1ij6w"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-base64
                         ocaml-alcotest
                         ocaml-crowbar
                         ocaml-fmt
                         ocaml-bechamel))
    (arguments `(#:package "eqaf"))
    (home-page "https://github.com/mirage/eqaf")
    (synopsis "Constant-time equal function on string")
    (description "This library implements various constant time algorithms,
first and foremost the @code{Eqaf.equal} equality testing function for
@code{string}.")
    (license license:expat)))

(define-public ocaml-eqaf-cstruct
  (package
    (inherit ocaml-eqaf)
    (name "ocaml5-eqaf-cstruct")
    (propagated-inputs (list ocaml-cstruct ocaml-eqaf))
    (arguments `(#:package "eqaf-cstruct"))))

(define-public ocaml-digestif
  (package
    (name "ocaml5-digestif")
    (version "1.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/digestif")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0qwyihi5bdqfy39m00db3v4simm6b0nbglav0zcdd00jpv6mgnc2"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-eqaf))
    (native-inputs (list ocaml-fmt
                         ocaml-alcotest
                         ocaml-bos
                         ocaml-astring
                         ocaml-fpath
                         ocaml-rresult
                         ocaml-crowbar))
    (home-page "https://github.com/mirage/digestif")
    (synopsis "Hashes implementations (SHA*, RIPEMD160, BLAKE2* and MD5)")
    (description "Digestif is a toolbox to provide hashes implementations in C
and OCaml.")
    (license license:isc)))

(define-public ocaml-mirage-crypto
  (package
    (name "ocaml5-mirage-crypto")
    (version "2.1.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mirage/mirage-crypto")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0kmssrc1ly8ww9spw8rx1jfkfp238k52jr0mp0hcxy69ff321nzc"))))
    (build-system dune-build-system)
    (native-inputs (list ocaml-ounit2 ocaml-ohex))
    (propagated-inputs (list ocaml-eqaf))
    (arguments
     `(#:package "mirage-crypto"
       #:phases (modify-phases %standard-phases
                  (add-after 'unpack 'fix-licenses
                    (lambda _
                      (delete-file "LICENSE.md.mirage-crypto-ec")
                      (delete-file "LICENSE.md.mirage-crypto-rng-mirage"))))))
    (home-page "https://github.com/mirage/mirage-crypto")
    (synopsis "Cryptographic primitives for OCaml, in OCaml (also used in MirageOS)")
    (description "This repository contains a small cryptographic library that
puts emphasis on the applicative style and ease of use. It includes basic
ciphers (AES, 3DES, RC4, ChaCha20/Poly1305), AEAD primitives (AES-GCM,
AES-CCM, ChaCha20/Poly1305), public-key primitives (RSA, DSA, DH), elliptic
curves (NIST P-256, P-384, P-521, and curve 25519), and a strong
RNG (Fortuna).")
    (license license:isc)))

(define-public ocaml-mirage-crypto-rng
  (package
    (inherit ocaml-mirage-crypto)
    (name "ocaml5-mirage-crypto-rng")
    (arguments
     (substitute-keyword-arguments (package-arguments ocaml-mirage-crypto)
       ((#:package _ #f) "mirage-crypto-rng")))
    (propagated-inputs
     (list ocaml-duration ocaml-logs ocaml-mirage-crypto ocaml-digestif))
    (native-inputs (list ocaml-ounit2 ocaml-randomconv ocaml-ohex))
    (synopsis "Cryptographically secure PRNG")
    (description "The main library of mirage-crypto-rng provides a random
number generator interface and two implementations, Fortuna and HMAC-DRBG. The
unix submodule also provides an implementation based on @code{getrandom()} and
@code{getentropy()}.")
    (license license:isc)))

(define-public ocaml-mirage-crypto-rng-mirage
  (package
    (inherit ocaml-mirage-crypto-rng)
    (name "ocaml5-mirage-crypto-rng-mirage")
    (arguments
     `(#:package "mirage-crypto-rng"
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'delete-licenses
           (lambda _
             (delete-file "LICENSE.md.mirage-crypto-ec")
             (rename-file "LICENSE.md.mirage-crypto-rng-mirage" "LICENSE.md"))))))
    (propagated-inputs
     (list ocaml-mirage-crypto-rng
           ocaml-duration
           ocaml-logs
           ocaml-lwt
           ocaml-mirage-runtime
           ocaml-mirage-sleep
           ocaml-mirage-mtime))
    (synopsis "Entropy collection for a cryptographically secure PRNG")
    (description "Mirage-crypto-rng-mirage provides entropy collection code
for the RNG.")
    (license license:bsd-2)))

(define-public ocaml-ansiterminal
  (package
    (name "ocaml5-ansiterminal")
    (version "0.8.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Chris00/ANSITerminal")
             (commit version)
             (recursive? #t)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "052qnc23vmxp90yympjz9q6lhqw98gs1yvb3r15kcbi1j678l51h"))))
    (build-system dune-build-system)
    (properties `((upstream-name . "ANSITerminal")))
    (home-page "https://github.com/Chris00/ANSITerminal")
    (synopsis
     "Basic control of ANSI-compliant terminals and the windows shell")
    (description
     "ANSITerminal is a module allowing use of color and cursor movement on ANSI
terminals.")
    ;; With static-linking exception
    (license license:lgpl3)))

(define-public ocaml-cairo2
  (package
    (name "ocaml5-cairo2")
    (version "0.6.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Chris00/ocaml-cairo")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zh9638vl9sp1k745qnzjmycsbkb9kya7qsh3yrxs48zn0hwznqn"))))
    (build-system dune-build-system)
    (arguments
     (list
      #:package "cairo2"))
    (inputs (list cairo))
    (native-inputs (list pkg-config))
    (home-page "https://github.com/Chris00/ocaml-cairo")
    (synopsis "Bindings for Cairo, a 2D Vector Graphics Library")
    (description
     "Ocaml-cairo2 is a set of bindings to Cairo, a 2D graphics library
with support for multiple output devices.  Currently supported output targets
include the X Window System, Quartz, Win32, image buffers, PostScript, PDF,
and SVG file output.")
    (license license:lgpl3+)))

(define-public ocaml-csv
  (package
    (name "ocaml5-csv")
    (version "2.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Chris00/ocaml-csv")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0y2hlqlmqs7r4y5mfzc5qdv7gdp3wxbwpz458vf7fj4593vg94cf"))))
    (build-system dune-build-system)
    (arguments
     `(#:package "csv"))
    (home-page "https://github.com/Chris00/ocaml-csv")
    (synopsis "Pure OCaml functions to read and write CSV")
    (description
     "@dfn{Comma separated values} (CSV) is a simple tabular format supported
by all major spreadsheets.  This library implements pure OCaml functions to
read and write files in this format as well as some convenience functions to
manipulate such data.")
    ;; This is LGPLv2.1 with an exception that allows packages statically-linked
    ;; against the library to be released under any terms.
    (license license:lgpl2.1)))

(define-public ocaml-camlpdf
  (package
    (name "ocaml5-camlpdf")
    (version "2.9.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/johnwhitington/camlpdf")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0as85qdci3wkbsirsdkjb7qzl49ifc3rydp6rj4fivgnhkmncw3z"))))
    (build-system ocaml-build-system)
    (arguments
     (list
      #:tests? #f ;no tests
      #:make-flags
      #~(list (string-append "CC="
                             #$(cc-for-target)))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-after 'unpack 'patch-makefile-shell
            (lambda _
              (patch-makefile-SHELL "OCamlMakefile")))
          (add-after 'install 'install-doc
            (lambda _
              (let ((doc (string-append #$output "/share/doc/"
                                        #$name "-"
                                        #$version)))
                (copy-recursively "doc/camlpdf/html"
                                  (string-append doc "/html"))))))))
    (home-page "https://github.com/johnwhitington/camlpdf")
    (synopsis "OCaml library for PDF file manipulation")
    (description
     "CamlPDF is an OCaml library that provides functionality for reading,
writing, and modifying PDF files.  It serves as the foundation for the
@command{cpdf} command-line tool and various API bindings.")
    (license license:lgpl2.1+)))

(define-public ocaml-benchmark
  (package
    (name "ocaml5-benchmark")
    (version "1.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Chris00/ocaml-benchmark")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "14grmnlv51pw7d093hk8wfj3nb8kp6lm1b7m3x7myxk87g16aig2"))))
    (build-system dune-build-system)
    (home-page "https://github.com/Chris00/ocaml-benchmark")
    (synopsis "Benchmark run times of OCaml code")
    (description
     "This OCaml module provides a set of tools to measure the run times of
your functions and to easily compare the results.  A statistical test
is used to determine whether differences across results are significant.")
    (license license:lgpl3+)))

(define-public ocaml-mparser
  (package
    (name "ocaml5-mparser")
    (version "1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/murmour/mparser")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "16j19v16r42gcsii6a337zrs5cxnf12ig0vaysxyr7sq5lplqhkx"))))
    (build-system dune-build-system)
    (arguments
     '(#:package "mparser"))
    (home-page "https://github.com/murmour/mparser")
    (synopsis "Simple monadic parser combinator library")
    (description
     "This library implements a rather complete and efficient monadic parser
combinator library similar to the Parsec library for Haskell by Daan Leijen and
the FParsec library for FSharp by Stephan Tolksdorf.")
    ;; With static linking exception.
    (license license:lgpl2.1+)))

(define-public ocaml-ppx-stable-witness
  (package
    (name "ocaml5-ppx-stable-witness")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_stable_witness" version
      "07af14w3xh9vy57gh31nrxaq9pg753jhlx4fwwi1ngccyd3nx3lk"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "ppx_stable_witness")))
    (home-page "https://github.com/janestreet/ppx_stable_witness")
    (synopsis "Marks a type as stable across versions")
    (description
     "This ppx extension is used for deriving a witness that a
type is intended to be stable.  In this context, stable means that the
serialization format will never change.  This allows programs running at
different versions of the code to safely communicate.")
    (license license:expat)))

(define-public ocaml-ppx-tydi
  (package
    (name "ocaml5-ppx-tydi")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_tydi" version
      "00q8yq74dgkw0wyljjnqday5vzkrzykyza4ady5b33r3hnxp0ikn"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "ppx_tydi")))
    (home-page "https://github.com/janestreet/ppx_tydi")
    (synopsis "PPX syntax for inferring a pattern type from an expression")
    (description
     "Provides a PPX for [let%tydi]: type-directed [let] bindings.  In
[let%tydi a = b in ...], [a]'s type is inferred from [b] rather than
the other way around.  This is convenient for record patterns whose
fields are not in scope.")
    (license license:expat)))

(define-public ocaml-typerep
  (package
    (name "ocaml5-typerep")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ocaml-typerep" version
      "0a9d55b13kg14k2nmmr26bkc11y6b4l6yqj0dq0d5iqbpix3f3c7"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base))
    (home-page "https://github.com/janestreet/typerep")
    (synopsis "Runtime representations of types")
    (description
     "Typerep is a library for representing OCaml types at runtime.")
    (license license:expat)))

(define-public ocaml-ppx-stable
  (package
    (name "ocaml5-ppx-stable")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_stable" version
      "1q9j217dfpshyb9r1is851w8rj30zs6g24z5ivdbqx4fai2j0l49"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "ppx_stable")))
    (home-page "https://github.com/janestreet/ppx_stable")
    (synopsis "Stable types conversions generator")
    (description "This package is a ppx extension for easier implementation of
conversion functions between almost identical types.")
    (license license:expat)))

(define-public ocaml-ppx-pipebang
  (package
    (name "ocaml5-ppx-pipebang")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_pipebang" version
      "14yz95fzw8l4lkzmiphksnw73h8hhd3wk1slgn8971a26g7va5hq"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-ppxlib))
    (properties `((upstream-name . "ppx_pipebang")))
    (home-page "https://github.com/janestreet/ppx_pipebang")
    (synopsis "Inline reverse application operators `|>` and `|!`")
    (description
     "This package provides a ppx rewriter that inlines reverse application
operators @code{|>} and @code{|!}.")
    (license license:expat)))

(define-public ocaml-fieldslib
  (package
    (name "ocaml5-fieldslib")
    (version "0.17.0")
    (source
     (janestreet-git-origin "fieldslib" version
      "09ba8z37ipyhb3mmhgf1pq4icviyi677dljr9rc3d1m0ckgxryb5"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "fieldslib")))
    (home-page "https://github.com/janestreet/fieldslib")
    (synopsis "Syntax extension for operations on record fields")
    (description
     "Syntax extension to define first class values representing
record fields, to get and set record fields, iterate and fold over all fields
of a record and create new record values.  In recent releases the
functionality has moved into ocaml-base, leaving this package as a
compatibility shim.")
    (license license:expat)))

(define-public ocaml-variantslib
  (package
    (name "ocaml5-variantslib")
    (version "0.17.0")
    (source
     (janestreet-git-origin "variantslib" version
      "1prfwpmj544lvsx5sgxc3l690y8f09imlyxk0xn52hnfqgbppymz"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "variantslib")))
    (home-page "https://github.com/janestreet/variantslib")
    (synopsis "Represents OCaml variants as first class values")
    (description
     "This library represents variants as first class values.  In recent releases
the functionality has moved into ocaml-base, leaving this package as a
compatibility shim.")
    (license license:expat)))

(define-public ocaml-ppx-fixed-literal
  (package
    (name "ocaml5-ppx-fixed-literal")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_fixed_literal" version
      "1iffidvi815nkyfyf5999h5gj45f5cvz81vsf2dyxzshysv9pbsy"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "ppx_fixed_literal")))
    (home-page "https://github.com/janestreet/ppx_fixed_literal")
    (synopsis "Simpler notation for fixed point literals")
    (description
     "@samp{ppx-fixed-literal} is a ppx rewriter that rewrites fixed point
literal of the  form 1.0v to conversion functions currently in scope.")
    (license license:expat)))

(define-public ocaml-ppx-disable-unused-warnings
  (package
    (name "ocaml5-ppx-disable-unused-warnings")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_disable_unused_warnings" version
      "0rcnknb6547n9z5akb05diklkzd71yfrgz5p12qlxynlynwqhx98"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib))
    (properties `((upstream-name . "ppx_disable_unused_warnings")))
    (home-page "https://github.com/janestreet/ppx_disable_unused_warnings")
    (synopsis "Simple ppx extension for commonly unused warnings")
    (description
     "This package expands @code{@@disable_unused_warnings} into
@code{@@warning \"-20-26-32-33-34-35-36-37-38-39-60-66-67\"}.")
    (license license:expat)))

(define-public ocaml-ppx-ignore-instrumentation
  (package
    (name "ocaml5-ppx-ignore-instrumentation")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_ignore_instrumentation" version
      "1v2prvv8s20xfc91jc0gwn0z2n7cragsfdd0cysb7c4zfbqnjxzg"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-ppxlib))
    (properties `((upstream-name . "ppx_ignore_instrumentation")))
    (home-page "https://github.com/janestreet/ppx_ignore_instrumentation")
    (synopsis "Ignore Jane Street specific instrumentation extensions")
    (description
     "Ignore Jane Street specific instrumentation extensions from internal
PPXs or compiler features not yet upstreamed.")
    (license license:expat)))

(define-public ocaml-ppx-fields-conv
  (package
    (name "ocaml5-ppx-fields-conv")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/ppx_fields_conv")
    (source
     (janestreet-git-origin "ppx_fields_conv" version
      "0d1lxqwxyqf3fgg48jpl6fzczllwhq3cyw65dsl9sc49187f23hl"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-fieldslib ocaml-ppxlib))
    (properties `((upstream-name . "ppx_fields_conv")))
    (synopsis
     "Generation of accessor and iteration functions for ocaml records")
    (description
     "Ppx_fields_conv is a ppx rewriter that can be used to define
first class values representing record fields, and additional routines, to get
and set record fields, iterate and fold over all fields of a record and create
new record values.")
    (license license:expat)))

(define-public ocaml-ppx-variants-conv
  (package
    (name "ocaml5-ppx-variants-conv")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_variants_conv" version
      "1xbml7df11n0fswlp1n12v6irqyd49d3wqbsbcz37b5vvdg6rzz2"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-variantslib ocaml-ppxlib))
    (properties `((upstream-name . "ppx_variants_conv")))
    (home-page "https://github.com/janestreet/ppx_variants_conv")
    (synopsis
     "Generation of accessor and iteration functions for OCaml variant types")
    (description
     "This package generates accessors and iteration functions for OCaml
variant types.")
    (license license:expat)))

(define-public ocaml-ppx-typerep-conv
  (package
    (name "ocaml5-ppx-typerep-conv")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_typerep_conv" version
      "05vqvpjzx34427qsnqmrcgs6d2688i14m50268xkgakgzvd8n6mg"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-typerep ocaml-ppxlib))
    (properties `((upstream-name . "ppx_typerep_conv")))
    (home-page "https://github.com/janestreet/ppx_typerep_conv")
    (synopsis "Generation of runtime types from type definitions")
    (description "This package can automatically generate runtime types
from type definitions.")
    (license license:expat)))

(define-public ocaml-ppx-optional
  (package
    (name "ocaml5-ppx-optional")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_optional" version
      "00gprmppf1w875r4r3bq9hfx333rarsnyxk1rmym66x53v73cz28"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppxlib ocaml-ppxlib-jane))
    (properties `((upstream-name . "ppx_optional")))
    (home-page "https://github.com/janestreet/ppx_optional")
    (synopsis "Pattern matching on flat options")
    (description
     "A ppx rewriter that rewrites simple match statements with an if then
else expression.")
    (license license:asl2.0)))

(define-public ocaml-ppx-custom-printf
  (package
    (name "ocaml5-ppx-custom-printf")
    (version "0.17.0")
    (home-page "https://github.com/janestreet/ppx_custom_printf")
    (source
     (janestreet-git-origin "ppx_custom_printf" version
      "17kaghmdfsmwh0br0m7v9b31lcfk1psq034ajnh2l508sdph6n0c"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-sexp-conv ocaml-ppxlib))
    (properties `((upstream-name . "ppx_custom_printf")))
    (synopsis "Printf-style format-strings for user-defined string conversion")
    (description "Extensions to printf-style format-strings for user-defined
string conversion.")
    (license license:asl2.0)))

(define-public ocaml-ppx-sexp-value
  (package
    (name "ocaml5-ppx-sexp-value")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_sexp_value" version
      "1cpp6wmkdadpdlbh0imapzs0qjn5p9cd78y35b9wvyj8s4n87pkz"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-here ocaml-ppx-sexp-conv
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_sexp_value")))
    (home-page "https://github.com/janestreet/ppx_sexp_value")
    (synopsis "Simplify building s-expressions from ocaml values")
    (description "@samp{ppx-sexp-value} is a ppx rewriter that simplifies
building s-expressions from ocaml values.")
    (license license:expat)))

(define-public ocaml-ppx-sexp-message
  (package
    (name "ocaml5-ppx-sexp-message")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_sexp_message" version
      "1q2di8vb0145xnxxf0qvjdrkiq32724j2wksm3imr06lqjz17n28"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-here ocaml-ppx-sexp-conv
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_sexp_message")))
    (home-page "https://github.com/janestreet/ppx_sexp_message")
    (synopsis "PPX rewriter for easy construction of s-expressions")
    (description
     "Ppx_sexp_message aims to ease the creation of canonical
S-expressions in OCaml.  This is mainly motivated by writing error and
debugging messages, where one needs to construct an S-expression based on
various element of the context such as function arguments.")
    (license license:expat)))

(define-public ocaml-sexp-pretty
  (package
    (name "ocaml5-sexp-pretty")
    (version "0.17.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/janestreet/sexp_pretty")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0dq1gk64rhzjznlnwv7135b3ww38pcw3yn1i8fsw003p1abhpj0d"))))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-base ocaml-sexplib ocaml-re))
    (properties `((upstream-name . "sexp_pretty")))
    (home-page "https://github.com/janestreet/sexp_pretty")
    (synopsis "S-expression pretty-printer")
    (description
     "Library for pretty-printing s-expressions, using better indentation
rules than the default pretty printer in Sexplib.")
    (license license:expat)))

(define-public ocaml-bin-prot
  (package
    (name "ocaml5-bin-prot")
    (version "0.17.0")
    (source
     (janestreet-git-origin "bin_prot" version
      "1f3a2a3fwiy2c8cydza9nkjry979dh58j2zk2g6qiybf4zq8l1z5"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base
                             ocaml-ppx-compare
                             ocaml-ppx-custom-printf
                             ocaml-ppx-fields-conv
                             ocaml-ppx-optcomp
                             ocaml-ppx-sexp-conv
                             ocaml-ppx-stable-witness
                             ocaml-ppx-variants-conv))
    (properties `((upstream-name . "bin_prot")))
    (home-page "https://github.com/janestreet/bin_prot")
    (synopsis "Binary protocol generator")
    (description
     "This library contains functionality for reading and writing
OCaml-values in a type-safe binary protocol.  It is extremely efficient,
typically supporting type-safe marshalling and unmarshalling of even highly
structured values at speeds sufficient to saturate a gigabit connection.  The
protocol is also heavily optimized for size, making it ideal for long-term
storage of large amounts of data.")
    (license license:expat)))

(define-public ocaml-ppx-bin-prot
  (package
    (name "ocaml5-ppx-bin-prot")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_bin_prot" version
      "03pf85zs4mabcs56gf3ib70ldz9rxlz4bfygcr6348cy113nsczm"))
    (build-system dune-build-system)
    (arguments
     ;; Cyclic dependency with ocaml-ppx-jane
     `(#:tests? #f))
    (propagated-inputs (list ocaml-base ocaml-bin-prot ocaml-ppx-here
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_bin_prot")))
    (home-page "https://github.com/janestreet/ppx_bin_prot")
    (synopsis "Generation of bin_prot readers and writers from types")
    (description "This PPX generates binary serialization and deserialization
functions from type definitions.")
    (license license:expat)))

(define-public ocaml-capitalization
  (package
    (name "ocaml5-capitalization")
    (version "0.17.0")
    (source
     (janestreet-git-origin "capitalization" version
      "0af3smzisx4prk96vq5rqikspmxzb1ai5gibhl8fa5wpwhxi5by2"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-base))
    (home-page "https://github.com/janestreet/capitalization")
    (synopsis "Defines case conventions and functions to rename identifiers")
    (description
     "This package defines case conventions and functions to rename identifiers
according to them.")
    (license license:expat)))

(define-public ocaml-ppx-string
  (package
    (name "ocaml5-ppx-string")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_string" version
      "001f92jh2jf3fp46j9hhkln6mlri11zpz1c811wz83ixmcjjz85m"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-base ocaml-stdio
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_string")))
    (home-page "https://github.com/janestreet/ppx_string")
    (synopsis "PPX extension for string interpolation")
    (description "This extension provides a syntax for string interpolation.")
    (license license:expat)))

(define-public ocaml-ppx-string-conv
  (package
    (name "ocaml5-ppx-string-conv")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_string_conv" version
      "1x5w45c20zx84ddjdrcafycyb7vqlhzg9gdnna15rig34mnyxrdg"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-capitalization ocaml-ppx-let
                             ocaml-ppx-string ocaml-ppxlib))
    (properties `((upstream-name . "ppx_string_conv")))
    (home-page "https://github.com/janestreet/ppx_string_conv")
    (synopsis "Ppx extension for generating `of_string` and `to_string`")
    (description
     "This extension derives `of_string` and `to_string` functions, primarily for
variant types.")
    (license license:expat)))

(define-public ocaml-base-bigstring
  (package
    (name "ocaml5-base-bigstring")
    (version "0.17.0")
    (source
     (janestreet-git-origin "base_bigstring" version
      "1qb02dzc7zhdmhzcw735is6hq8mbbfdw2y626srl3mwlaf8ysq5l"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-int-repr ocaml-ppx-jane))
    (properties `((upstream-name . "base_bigstring")))
    (home-page "https://github.com/janestreet/base_bigstring")
    (synopsis "String type based on [Bigarray], for use in I/O and C-bindings")
    (description "This package provides string type based on [Bigarray], for
use in I/O and C-bindings.")
    (license license:expat)))

(define-public ocaml-ppx-module-timer
  (package
    (name "ocaml5-ppx-module-timer")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_module_timer" version
      "1wic880klh1bpy43jp5gh3hvw3a3znn9alvryhj1n0s97wi3asir"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-base ocaml-stdio
                             ocaml-time-now ocaml-ppxlib))
    (properties `((upstream-name . "ppx_module_timer")))
    (home-page "https://github.com/janestreet/ppx_module_timer")
    (synopsis "Ppx rewriter that records top-level module startup times")
    (description "Modules using @samp{ppx_module_timer} have instrumentation
to record their startup time.")
    (license license:expat)))

(define-public ocaml-ppx-bench
  (package
    (name "ocaml5-ppx-bench")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_bench" version
      "0npwvfg2rgwry645rck4vsfi7xim2pd5mgbb90x9z6br495rjylw"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-ppx-inline-test ocaml-ppxlib))
    (properties `((upstream-name . "ppx_bench")))
    (home-page "https://github.com/janestreet/ppx_bench")
    (synopsis "Syntax extension for writing in-line benchmarks in ocaml code")
    (description
     "This extension is for writing in-line benchmarks in ocaml code.  These benchmarks
are intended to be used with the runner provided by the core_bench library.")
    (license license:expat)))

(define-public ocaml-ppx-log
  (package
    (name "ocaml5-ppx-log")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_log" version
      "13hcsjx13yma4215fk4nc52vf0vpf6s2186pb8wyiqa7w9cy6ncn"))
    (build-system dune-build-system)
    (arguments
     ;; Dune file for tests appears broken. Sample error: "No
     ;; rule found for test/jbuild"
     `(#:tests? #f))
    (propagated-inputs (list ocaml-base
                             ocaml-ppx-compare
                             ocaml-ppx-enumerate
                             ocaml-ppx-expect
                             ocaml-ppx-fields-conv
                             ocaml-ppx-here
                             ocaml-ppx-let
                             ocaml-ppx-sexp-conv
                             ocaml-ppx-sexp-message
                             ocaml-ppx-sexp-value
                             ocaml-ppx-string
                             ocaml-ppx-variants-conv
                             ocaml-sexplib
                             ocaml-stdio
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_log")))
    (home-page "https://github.com/janestreet/ppx_log")
    (synopsis "Extension nodes for lazily rendering log messages")
    (description "This package provides ppx_sexp_message-like extension
nodes for lazily rendering log messages.")
    (license license:expat)))

(define-public ocaml-ppx-diff
  (package
    (name "ocaml5-ppx-diff")
    (version "0.17.1")
    (source
     (janestreet-git-origin "ppx_diff" version
      "07lypj65xhnxyx4ymf6skh68kndzvwpgnfb4rxhwqdg3hc8fav3r"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base
                             ocaml-gel
                             ocaml-ppx-compare
                             ocaml-ppx-enumerate
                             ocaml-ppx-jane
                             ocaml-ppxlib-jane
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_diff")))
    (home-page "https://github.com/janestreet/ppx_diff")
    (synopsis "Generates the implementation of [Ldiffable.S].")
    (description
     "A PPX rewriter that generates the implementation of
[Ldiffable.S].  Generates diffs and update functions for OCaml types.")
    (license license:expat)))

(define-public ocaml-splittable-random
  (package
    (name "ocaml5-splittable-random")
    (version "0.17.0")
    (source
     (janestreet-git-origin "splittable_random" version
      "0q25b8cq94n09dby97rv1qqmlymsczr9yabvvxf1c63vpp284mif"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-assert ocaml-ppx-bench
                             ocaml-ppx-inline-test ocaml-ppx-sexp-message))
    (properties `((upstream-name . "splittable_random")))
    (home-page "https://github.com/janestreet/splittable_random")
    (synopsis "PRNG that can be split into independent streams")
    (description
     "This package provides a
@acronym{PRNG,pseudo-random number generator} which can also be split to
produce a second, independent stream of random values.  The algorithm
sacrifices cryptographic-quality randomness in favor of performance.")
    (license license:expat)))

(define-public ocaml-spawn
  (package
    (name "ocaml5-spawn")
    (version "0.17.0")
    (source
     (janestreet-git-origin "spawn" version
      "0wxp4yl8hjw1g68j6gii84agd3n31gcc99nrfxbnrfxrn4nic510"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-odoc))
    (native-inputs (list ocaml-ppx-expect))
    (home-page "https://github.com/janestreet/spawn")
    (synopsis "Utilities for spawning sub-processes")
    (description
     "Spawn is a small library exposing only one functionality: spawning
sub-process.  It has three main goals:

@itemize
@item provide missing features of Unix.create_process such as providing a
working directory,
@item provide better errors when a system call fails in the
sub-process.  For instance if a command is not found, you get a proper
@code{Unix.Unix_error} exception,
@item improve performances by using vfork when available.  It is often
claimed that nowadays fork is as fast as vfork, however in practice
fork takes time proportional to the process memory while vfork is
constant time.  In application using a lot of memory, vfork can be
thousands of times faster than fork.
@end itemize")
    (license license:asl2.0)))

(define-public ocaml-ppx-jane
  (package
    (name "ocaml5-ppx-jane")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ppx_jane" version
      "1jym28vadcyc32vw0kmn1cw4lrsis8w25fk8f03mv4c9p1pjh0hy"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base-quickcheck
                             ocaml-ppx-assert
                             ocaml-ppx-base
                             ocaml-ppx-bench
                             ocaml-ppx-bin-prot
                             ocaml-ppx-custom-printf
                             ocaml-ppx-disable-unused-warnings
                             ocaml-ppx-expect
                             ocaml-ppx-fields-conv
                             ocaml-ppx-fixed-literal
                             ocaml-ppx-here
                             ocaml-ppx-ignore-instrumentation
                             ocaml-ppx-inline-test
                             ocaml-ppx-let
                             ocaml-ppx-log
                             ocaml-ppx-module-timer
                             ocaml-ppx-optcomp
                             ocaml-ppx-optional
                             ocaml-ppx-pipebang
                             ocaml-ppx-sexp-message
                             ocaml-ppx-sexp-value
                             ocaml-ppx-stable
                             ocaml-ppx-string
                             ocaml-ppx-string-conv
                             ocaml-ppx-tydi
                             ocaml-ppx-typerep-conv
                             ocaml-ppx-variants-conv
                             ocaml-ppxlib))
    (properties `((upstream-name . "ppx_jane")))
    (home-page "https://github.com/janestreet/ppx_jane")
    (synopsis "Standard Jane Street ppx rewriters")
    (description "This package installs a ppx-jane executable, which is a ppx
driver including all standard Jane Street ppx rewriters.")
    (license license:expat)))

(define-public ocaml-uopt
  (package
    (name "ocaml5-uopt")
    (version "0.17.0")
    (source
     (janestreet-git-origin "uopt" version
      "1hxdm39g9922ngvr29vs2y2jdsq8k29hbqhc2y2wqjbla4jqai5p"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-jane))
    (home-page "https://github.com/janestreet/uopt")
    (synopsis "An [option]-like type that incurs no allocation.")
    (description
     "Uopt provides an unboxed option type, for use in high-performance
systems which avoid allocation.  It has several downsides as compared to
[option], and is not recommended for use in general-purpose software.")
    (license license:expat)))

(define-public ocaml-int-repr
  (package
    (name "ocaml5-int-repr")
    (version "0.17.0")
    (source
     (janestreet-git-origin "int_repr" version
      "008gmlc5bw7gi15kgijmcrx9wkq9gh6rch0gldq1vk3r1z7q1rn9"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-jane))
    (properties `((upstream-name . "int_repr")))
    (home-page "https://github.com/janestreet/int_repr")
    (synopsis "Integer types of various widths")
    (description "This library provides types for integers of various widths.")
    (license license:expat)))

(define-public ocaml-gel
  (package
    (name "ocaml5-gel")
    (version "0.17.0")
    (source
     (janestreet-git-origin "gel" version
      "0j614lb2blb2zn8pqx51jx19pwhd8vv8ki3fm3sp0da8nb2yaq6c"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-base ocaml-ppx-jane))
    (home-page "https://github.com/janestreet/gel")
    (synopsis "Treats local fields as global values")
    (description
     "This library is used to mark non-record fields as global.  GEL stands for
``Global Even if inside a Local''.")
    (license license:expat)))

(define-public ocaml-protocol-version-header
  (package
    (name "ocaml5-protocol-version-header")
    (version "0.17.0")
    (source
     (janestreet-git-origin "protocol_version_header" version
      "1pkj6b2hhvbqs4dbjchdb214bwk1qlxnzibgyfl3x6k6m2yvib2q"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-core ocaml-ppx-jane))
    (properties `((upstream-name . "protocol_version_header")))
    (home-page "https://github.com/janestreet/protocol_version_header")
    (synopsis "API for Protocol versioning")
    (description
     "This library offers a lightweight way for applications protocols to
version themselves.  The more protocols that add themselves to
@code{Known_protocol}, the nicer error messages we will get when connecting to
a service while using the wrong protocol.")
    (license license:expat)))

(define-public ocaml-intrinsics
  (package
    (name "ocaml5-intrinsics")
    (version "0.17.0")
    (source
     (janestreet-git-origin "ocaml_intrinsics" version
      "04pkfws8xj8z842c03qv961d22rg866zf02nmwrid62sy9j7mnrm"))
    (build-system dune-build-system)
    (propagated-inputs (list dune-configurator))
    (native-inputs (list ocaml-expect-test-helpers-core ocaml-core))
    (properties `((upstream-name . "ocaml_intrinsics")))
    (home-page "https://github.com/janestreet/ocaml_intrinsics")
    (synopsis "AMD64 intrinsics with emulated fallbacks")
    (description
     "Provides an OCaml interface to operations that have dedicated hardware
instructions on some micro-architectures, with default implementations using C
stubs for all targets.")
    (license license:expat)))

(define-public ocaml-textutils-kernel
  (package
    (name "ocaml5-textutils-kernel")
    (version "0.17.0")
    (source
     (janestreet-git-origin "textutils_kernel" version
      "0al68g4spx6rn4is09v7f6hargd18raz0x4zah8hwjqildn33487"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-core ocaml-ppx-jane ocaml-uutf))
    (properties `((upstream-name . "textutils_kernel")))
    (home-page "https://github.com/janestreet/textutils_kernel")
    (synopsis "Portable utilities for formatting terminal output")
    (description
     "The subset of textutils using only core_kernel and working in
javascript.")
    (license license:expat)))

(define-public ocaml-textutils
  (package
    (name "ocaml5-textutils")
    (version "0.17.0")
    (source
     (janestreet-git-origin "textutils" version
      "000jxpfpczjr5pm3gf77kg8h488b9f1fmirrrb4iv4szkym2r7r7"))
    (build-system dune-build-system)
    (propagated-inputs (list ocaml-core
                             ocaml-core-kernel
                             ocaml-core-unix
                             ocaml-ppx-jane
                             ocaml-textutils-kernel
                             ocaml-uutf))
    (home-page "https://github.com/janestreet/textutils")
    (synopsis "Jane Street utilities for formatting terminal output")
    (description
     "Utilities for working with terminal output, such as color printing.")
    (license license:expat)))

;;;
;;; Avoid adding new packages to the end of this file. To reduce the chances
;;; of a merge conflict, place them above by existing packages with similar
;;; functionality or similar names.
;;;
