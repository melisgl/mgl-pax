;;;; -*- mode: Lisp -*-

;;; This is in a separate .asd file to help OS-level packaging
;;; (https://github.com/melisgl/try/issues/5) by making the dependency
;;; graph of .asd files (as opposed to that of ASDF systems) acyclic.
(asdf:defsystem "mgl-pax-bootstrap"
  :licence "MIT, see COPYING."
  :author "Gábor Melis"
  :mailto "mega@retes.hu"
  :description "Use the [mgl-pax][asdf:system] system. This system is
  not for public consumption but solely for systems on which PAX
  depends and which also use PAX."
  :around-compile (lambda (thunk)
                    (with-compilation-unit (:override t)
                      (funcall thunk)))
  :components ((:module "src/bootstrap/"
                :serial t
                :components ((:file "package")
                             (:file "package-local-nicknames")
                             (:file "basics")
                             (:file "pax-world")))))
