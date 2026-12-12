;;;; We do not yet have MGL-PAX:DEFINE-PACKAGE.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (locally
      (declare #+sbcl
               (sb-ext:muffle-conditions sb-int:package-at-variance))
    (handler-bind
        (#+sbcl (sb-int:package-at-variance #'muffle-warning))
      ;; Foreshadow some symbols that MGL-PAX-BOOTSTRAP interns, which
      ;; would otherwise lead to conflicts when DREF-EXT is finally
      ;; :USEd. The alternative of SHADOWING-IMPORTing these just
      ;; before (USE-PACKAGE :DREF-EXT) would be annoying because in
      ;; this case recompiling MGL-PAX-BOOTSTRAP dumps a fasl with
      ;; references to DREF-EXT:LOCATIVE-TYPE in it, which then fails
      ;; to load into a fresh lisp because DREF-EXT is not yet
      ;; defined.
      (defpackage :dref-ext
        (:use #:common-lisp)
        (:export #:locative-type #:locative-args))
      (defpackage :dref
        (:use #:common-lisp)
        (:export #:source-location)))))

(defpackage :mgl-pax-pln
  (:nicknames #:pax-pln)
  (:documentation "A portable interface to package-local nicknames.")
  #+package-local-nicknames
  (:import-from #+sbcl #:sb-ext
                #+abcl #:ext
                #+allegro #:excl
                #+ccl  #:ccl
                #+clisp #:ext
                #+clasp #:ext
                #+ecl #:ext
                #+lispworks #:hcl
                #-(or sbcl abcl allegro ccl clisp clasp ecl lispworks)
                #:package-local-nicknames
   #:package-local-nicknames
   #:package-locally-nicknamed-by-list
   #:add-package-local-nickname
   #:remove-package-local-nickname)
  (:export
   #:package-local-nicknames
   #:package-locally-nicknamed-by-list
   #:add-package-local-nickname
   #:remove-package-local-nickname))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (locally
      (declare #+sbcl
               (sb-ext:muffle-conditions sb-int:package-at-variance))
    (handler-bind
        (#+sbcl (sb-int:package-at-variance #'muffle-warning))
      (defpackage :mgl-pax
        (:nicknames #:pax)
        (:documentation "See MGL-PAX::@PAX-MANUAL.")
        (:use #:common-lisp #:dref #:dref-ext #:mgl-pax-pln)
        (:export
         ;; Defined in MGL-PAX-BOOTSTRAP.
         #:define-package
         #:defsection #:section
         #:exportable-reference-p
         #:exportable-locative-type-p
         #:define-concept #:concept
         #:define-glossary-term #:glossary-term
         #:make-github-source-uri-fn
         #:make-git-source-uri-fn
         #:register-doc-in-pax-world
         ;; Not defined. Provided for importing convenience.
         #:clhs)))))
