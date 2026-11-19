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

(define-module (guix build-system janet)
  #:use-module (guix build janet-build-system)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system)
  #:use-module (guix gexp)
  #:use-module (guix monads)
  #:use-module (guix packages)
  #:use-module (guix search-paths)
  #:use-module (guix store)
  #:use-module (guix utils)
  #:export (janet-build-system))

(define (default-janet)
  (@* (gnu packages lisp) janet))

(define (default-janet-spork)
  (@* (gnu packages lisp) janet-spork))

(define %janet-path "janet-path")

(define %janet-build-type "release")

(define %janet-lib "/lib/janet")

(define* (janet-build name
                      inputs
                      #:key
                      (janet-path %janet-path)
                      (janet-build-type %janet-build-type)
                      (janet-lib %janet-lib)
                      source
                      (tests? #t)
                      (phases '%standard-phases)
                      (outputs '("out"))
                      (search-paths '())
                      (system (%current-system))
                      (guile #f)
                      (imported-modules `((guix build janet-build-system)
                                          (guix build union)
                                          ,@%default-gnu-imported-modules))
                      (modules '((guix build janet-build-system)
                                 (guix build utils))))
  (define builder
    (with-imported-modules imported-modules
      #~(begin
          (use-modules #$@(sexp->gexp modules))
          #$(with-build-variables inputs outputs
              #~(janet-build
                 #:name #$(environment-variable "#:name" name)
                 #:janet-path #$(environment-variable
                                 "#:janet-path" janet-path)
                 #:janet-build-type #$(environment-variable
                                       "#:janet-build-type" janet-build-type)
                 #:janet-lib #$(environment-variable "#:janet-lib" janet-lib)
                 #:source #+(environment-variable "#:source" source)
                 #:system #$(environment-variable "#:system" system)
                 #:tests? #$(environment-variable "#:tests?" tests?)
                 #:phases (primitive-eval
                           #$(environment-variable "#:phases" phases))
                 #:outputs #$(outputs->gexp outputs)
                 #:search-paths #$(environment-variable
                                   "#:search-paths"
                                   (map search-path-specification->sexp
                                        search-paths))
                 #:inputs (primitive-eval
                           #$(environment-variable
                              "#:inputs" (input-tuples->gexp inputs))))))))
  (mlet %store-monad ((guile (package->derivation (or guile (default-guile))
                                                  system
                                                  #:graft? #f)))
    (gexp->derivation name
                      builder
                      #:system system
                      #:graft? #f
                      #:target #f
                      #:guile-for-build guile
                      #:script-name "janet-builder")))

(define* (lower name
                #:key
                (janet (default-janet))
                (janet-spork (default-janet-spork))
                (inputs '())
                (native-inputs '())
                (propagated-inputs '())
                (tests? #t)
                outputs
                source
                system
                target
                #:allow-other-keys #:rest arguments)
  (let ((private-keywords
         '(#:inputs #:native-inputs
           #:outputs #:system #:target
           #:janet #:janet-spork))
        (build-inputs
         `(,@(standard-packages)
           ("janet" ,janet)
           ("janet-spork" ,janet-spork)
           ,@inputs
           ,@native-inputs)))
    (bag (name name)
         (system system)
         (build-inputs build-inputs)
         (host-inputs (if target inputs '()))
         (outputs outputs)
         (build janet-build)
         (arguments (strip-keyword-arguments private-keywords arguments)))))

(define janet-build-system
  (build-system (name 'janet)
                (description "The standard Janet build system")
                (lower lower)))
