;;;; -*- mode: Lisp -*-

;;; See MGL-PAX::@PAX-MANUAL for the user guide.
(asdf:defsystem "mgl-pax"
  :licence "MIT, see COPYING."
  :version (:read-file-form "version.lisp-expr")
  :author "Gábor Melis"
  :mailto "mega@retes.hu"
  :homepage "http://github.com/melisgl/mgl-pax"
  :bug-tracker "https://github.com/melisgl/mgl-pax/issues"
  :source-control (:git "https://github.com/melisgl/mgl-pax.git")
  :description "Documentation system, browser, generator. See the
  MGL-PAX::@PAX-MANUAL."
  :long-description "The base system. See MGL-PAX::@LINKS-AND-SYSTEMS."
  :depends-on ("autoload" "mgl-pax-bootstrap" "dref" "named-readtables"
               "pythonic-string-reader"
                (:feature :sbcl (:require "sb-cltl2")))
  :defsystem-depends-on ("autoload")
  :class "autoload:autoload-system"
  :auto-depends-on ("mgl-pax/navigate" "mgl-pax/document"
                    "mgl-pax/transcribe" "mgl-pax/web")
  :auto-loaddefs ("src/base/loaddefs.lisp" :packages #:mgl-pax)
  ;; We compile each file in a separate compilation unit (even though
  ;; they are all nested in another WITH-COMPILATION-UNIT) to get
  ;; warnings about forward references from one file to a later one.
  :around-compile (lambda (thunk)
                    (with-compilation-unit (:override t)
                      (funcall thunk)))
  :components ((:module "src/base/"
                :serial t
                :components ((:file "loaddefs")
                             (:file "pax")
                             (:file "extension-api")
                             (:file "document-early")
                             (:file "transcribe-early")
                             (:file "locatives-early"))))
  :in-order-to ((asdf:test-op (asdf:test-op "mgl-pax-test"))))

(asdf:defsystem "mgl-pax/navigate"
  ;; KLUDGE: Prevent inheritance of slot values from the MGL-PAX
  ;; system to keep the generated documentation lean.
  :licence ""
  :author ""
  :mailto ""
  :homepage ""
  :bug-tracker ""
  :source-control ""
  :description "Support for MGL-PAX::@NAVIGATING-IN-EMACS via SLIME's
  or SLY's `MGL-PAX::@M-.` in [MGL-PAX][mgl-pax::@pax-manual]."
  :depends-on ("alexandria" "autoload-doc" "mgl-pax" "dref/full"
               (:feature (:not :swank) "swank"))
  :defsystem-depends-on ("autoload")
  :class "autoload:autoload-system"
  :around-compile (lambda (thunk)
                    (with-compilation-unit (:override t)
                      (funcall thunk)))
  :components ((:module "src/navigate/"
                :serial t
                :components ((:file "package")
                             (:file "util")
                             (:file "interaction-mode")
                             (:file "hyperspec")
                             (:file "parse")
                             (:file "locatives")
                             (:file "sections")
                             (:file "navigate"))))
  :in-order-to ((asdf:test-op (asdf:test-op "mgl-pax-test"))))

(asdf:defsystem "mgl-pax/document"
  :licence ""
  :author ""
  :mailto ""
  :homepage ""
  :bug-tracker ""
  :source-control ""
  :description "Support for MGL-PAX::@GENERATING-DOCUMENTATION in
  [MGL-PAX][mgl-pax::@pax-manual]."
  :depends-on ("3bmd" "3bmd-ext-code-blocks" "3bmd-ext-math"
               "alexandria" "autoload-doc" "colorize" "md5" "mgl-pax/navigate"
               "mgl-pax/transcribe" "trivial-utf-8")
  :defsystem-depends-on ("autoload")
  :class "autoload:autoload-system"
  :around-compile (lambda (thunk)
                    (with-compilation-unit (:override t)
                      (funcall thunk)))
  :components ((:module "src/document/"
                :serial t
                :components ((:file "util")
                             (:file "url")
                             (:file "markdown")
                             (:file "stream-spec")
                             (:file "docstring")
                             (:file "index-early")
                             (:file "document-object")
                             (:file "document")
                             (:file "dynamic-section")
                             (:file "index")
                             (:file "pandoc")
                             (:file "document-util")
                             (:file "doc")
                             (:file "browse"))))
  :in-order-to ((asdf:test-op (asdf:test-op "mgl-pax-test"))))

(asdf:defsystem "mgl-pax/web"
  :licence ""
  :author ""
  :mailto ""
  :homepage ""
  :bug-tracker ""
  :source-control ""
  :description "Web server for MGL-PAX::@BROWSING-LIVE-DOCUMENTATION
  in [MGL-PAX][mgl-pax::@pax-manual].

  On ABCL, you need to install JNA in some way, else you get a `Class
  not found: com.sun.jna.Pointer ` compilation error. See
  `.github/workflows/test.yml` for an example of how that's done.

  On CLISP, this is not supported due to HUNCHENTOOT's
  BORDEAUX-THREADS dependency lacking CLISP support.

  On CMUCL, HUNCHENTOOT's CL+SSL dependency doesn't compile
  (<https://github.com/cl-plus-ssl/cl-plus-ssl/issues/195>)."
  :depends-on ("hunchentoot" "mgl-pax/document")
  :defsystem-depends-on ("autoload")
  :class "autoload:autoload-system"
  :around-compile (lambda (thunk)
                    (with-compilation-unit (:override t)
                      (funcall thunk)))
  :components ((:module "src/web/"
                :serial t
                :components ((:file "web"))))
  :in-order-to ((asdf:test-op (asdf:test-op "mgl-pax-test"))))

(asdf:defsystem "mgl-pax/transcribe"
  :licence ""
  :author ""
  :mailto ""
  :homepage ""
  :bug-tracker ""
  :source-control ""
  :description "Support for MGL-PAX::@TRANSCRIPTS in
  [MGL-PAX][mgl-pax::@pax-manual]."
  :depends-on ("alexandria" "mgl-pax/navigate")
  :defsystem-depends-on ("autoload")
  :class "autoload:autoload-system"
  :around-compile (lambda (thunk)
                    (with-compilation-unit (:override t)
                      (funcall thunk)))
  :components ((:module "src/transcribe/"
                :serial t
                :components ((:file "transcribe"))))
  :in-order-to ((asdf:test-op (asdf:test-op "mgl-pax-test"))))

(asdf:defsystem "mgl-pax/full"
  :licence ""
  :author ""
  :mailto ""
  :homepage ""
  :bug-tracker ""
  :source-control ""
  :description "The [`mgl-pax`][asdf:system] system with all features
  preloaded."
  :depends-on ("mgl-pax/navigate" "mgl-pax/document"
               #-(or clisp cmucl) "mgl-pax/web"
               "mgl-pax/transcribe")
  :defsystem-depends-on ("autoload")
  :class "autoload:autoload-system"
  :in-order-to ((asdf:test-op (asdf:test-op "mgl-pax-test"))))
