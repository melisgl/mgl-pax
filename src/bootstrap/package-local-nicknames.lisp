;;;; Package-local nicknames

(in-package :mgl-pax-pln)

;;;; TRIVIAL-PACKAGE-LOCAL-NICKNAMES fails to load if package-local
;;;; nicknames are not supported. UIOP fails at run-time, which is
;;;; better, but SBCL's UIOP does not have package-local nicknames
;;;; support, so we import stuff in the MGL-PAX-PLN package definition
;;;; and provide a dummy implementation here.

#-package-local-nicknames
(progn
  (defun package-local-nicknames (package)
    (declare (ignore package))
    ())

  (defun package-locally-nicknamed-by-list (package)
    (declare (ignore package))
    ())

  (defun add-package-local-nickname (local-nickname actual-package package)
    (declare (ignore local-nickname actual-package package))
    (error "~S not implemented on this Lisp." 'add-package-local-nickname))

  (defun remove-package-local-nickname (local-nickname package)
    (declare (ignore local-nickname package))))
