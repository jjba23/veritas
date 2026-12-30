;; veritas
;;
;; SPDX-License-Identifier: MIT
;; Copyright ?? Josep Bigorra <jjbigorra@gmail.com>

;; The package of this checkout as it stands, the Guix half of what
;; `default.nix' is to Nix: it builds the working tree rather than a released
;; tag, so a change that breaks the package breaks it here first.  Veritas is
;; not in upstream Guix, so this file is how a Guix machine installs it:
;;
;;   guix package -f guix.scm     ; install it into the profile
;;   guix build -f guix.scm       ; build it, and print the store directory
;;   guix shell -f guix.scm       ; a shell with the installed command
;;
;; What it installs is what the other recipes install: the modules of the
;; library, the launcher that runs a suite, the manual page and the guide.

(use-modules ((guix licenses)
              #:prefix license:)
             (guix build-system guile)
             (guix gexp)
             (guix packages)
             (guix utils)
             (gnu packages bash)
             (gnu packages guile)
             (gnu packages guile-xyz))

(package
  (name "guile-veritas")
  (version "1.7.1")
  (source
   (local-file "."
               "veritas-checkout"
               #:recursive? #t
               ;; History is no part of the package, and a run's output
               ;; under `reports' would make the store copy differ every
               ;; time the suite runs.
               #:select? (lambda (file stat)
                           (and (not (string-contains file "/.git"))
                                (not (string-contains file "/reports"))))))
  (build-system guile-build-system)
  (arguments
   (list
    #:source-directory "src"
    #:documentation-file-regexp "\\.org$"
    ;; The suite is not run here: two of its files start a server on
    ;; 127.0.0.1 and a fake container runtime with a `#!/bin/sh' shebang,
    ;; and the build sandbox has neither a shell at that path nor a
    ;; listening loopback.  CI runs it (`maak test'), as does every other
    ;; recipe in `packaging/', outside a sandbox.
    #:phases
    #~(modify-phases %standard-phases
        (add-after 'install-documentation 'install-launcher
          (lambda* (#:key inputs outputs #:allow-other-keys)
            (let* ((out (assoc-ref outputs "out"))
                   (version #$(version-major+minor (package-version guile-3.0)))
                   (scm (string-append "/share/guile/site/" version))
                   (go (string-append "/lib/guile/" version "/site-ccache"))
                   (fibers (assoc-ref inputs "guile-fibers"))
                   (json (assoc-ref inputs "guile-json"))
                   (bin (string-append out "/bin/veritas")))
              (install-file "bin/veritas"
                            (string-append out "/bin"))
              (substitute* bin
                ;; A checkout has `src' beside the launcher; installed there
                ;; is none, so the load path is the site directory instead.
                (("[$]here/../src")
                 (string-append out scm))
                ;; The interpreter is the one the package was built with, so
                ;; the command runs with or without Guile in the profile.
                (("exec guile ")
                 (string-append "exec "
                                (assoc-ref inputs "guile") "/bin/guile ")))
              ;; Fibers and JSON are load-time needs of the installed modules.
              ;; They are propagated for a profile, and named here for a shell
              ;; that holds this package alone and so has no Guile to declare
              ;; the search paths from.
              (wrap-program bin
                `("GUILE_LOAD_PATH" prefix
                  (,(string-append out scm) ,(string-append fibers scm)
                   ,(string-append json scm)))
                `("GUILE_LOAD_COMPILED_PATH" prefix
                  (,(string-append out go) ,(string-append fibers go)
                   ,(string-append json go))))
              (install-file "man/veritas.1"
                            (string-append out "/share/man/man1"))))))))
  (inputs (list bash-minimal guile-3.0))
  ;; Guile is not propagated: a profile that already holds another Guile would
  ;; refuse the install rather than pick one.
  (propagated-inputs (list guile-fibers guile-json-4))
  (home-page "https://github.com/jjba23/veritas")
  (synopsis "Testing framework for Guile Scheme")
  (description
   "Veritas is a testing framework for GNU Guile: a test is a form, a failure
is a sentence, and the report is the hierarchy the caller wrote.  A suite can
be shuffled, run in parallel worker processes, filtered by tag or by name and
rerun from the diff that reached it.  This package installs the library, the
@command{veritas} runner and its manual page.")
  (license license:expat))
