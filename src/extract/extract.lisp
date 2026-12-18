;;;; Dumb, snippet-based source extractor for DEFINE-DOCOVER
;;;;
;;;; API and documentation by me, code mostly by Gemini.

(in-package #:mgl-pax)

(in-readtable pythonic-string-syntax)

(defstruct extract
  name
  locative
  (arglist nil :type (or list string))
  (docstring nil :type (or string nil))
  (file nil :type (or pathname string nil))
  (file-position nil :type (or unsigned-byte nil))
  snippet)

(defun/auto extract-docovers-from-file (file specs
                                       &key (syntax :auto)
                                       (package nil package-p)
                                       (source-location-file
                                        nil source-location-file-p))
  """Extract documentation definitions from FILE according to SPECS
  and return them as a list of opaque objects suitable as the EXTRACTS
  argument of WRITE-DEFINE-DOCOVER-FORMS.

  - __SYNTAX__ is :CL, :ELISP, or :AUTO. If :AUTO, the effective
    syntax is :ELISP if FILE has PATHNAME-TYPE `el`, else :CL.

  - __PACKAGE__ governs the *PACKAGE* in use for any READs
    performed (i.e. in the :AS-STRING NIL case). If PACKAGE is given,
    then that value is used. Else, the package is heuristically
    inferred from the first subform (see SPECS below) prefix-matching
    either `(in-package` or `(cl:in-package`. If there is no such
    match, *PACKAGE* is used.

  - __SOURCE-LOCATION-FILE__, if given, overrides FILE in the recorded
    source locations.

  - __SPECS__ is a list of the form

          (snippet &key name locative arglist docstring)

      - SNIPPET: A string (e.g. `\"(defun foo (\"`). The first
        case-sensitive match of SNIPPET in FILE identifies the beginning
        of the definition form to extract.

      - NAME: A [plist][clhs] of :INDEX, :AS-STRING, :VALUE. :INDEX
        defaults to 1, :AS-STRING to `(EQ SYNTAX :ELISP)`.

          - :INDEX is the index of the subform of the matched form to
            extract as the name.

          - If :AS-STRING, the name form is not READ but returned as a
            STRING.

          - If :VALUE is non-NIL, then :INDEX and :AS-STRING are ignored
            and the given value is the name.

      - LOCATIVE: If NIL, the locative is heuristically inferred from the
        name of the operator (subform 0) and SYNTAX. If the locative
        cannot be determined, an error is signalled. If non-NIL, its
        value is used.

      - `\ARGLIST`: A plist like NAME, but :INDEX defaults to 2. If
        the arglist is extracted with :AS-STRING true, then the outer
        parens are removed.

      - `\DOCSTRING`: A plist like NAME, but :INDEX defaults to 3, and
        :AS-STRING defaults to NIL."""
  (check-type syntax (member :cl :elisp :auto))
  (let* ((pathname (pathname file))
         (syntax (if (eq syntax :auto)
                     (if (string-equal (pathname-type pathname) "el")
                         :elisp
                         :cl)
                     syntax))
         (text (uiop:read-file-string pathname))
         (*package* (if (eq syntax :cl)
                        (if package-p
                            (find-package package)
                            (or (infer-package-from-text text)
                                *package*))
                        *package*))
         (source-location-file (if source-location-file-p
                                   source-location-file
                                   pathname))
         (elisp-p (eq syntax :elisp)))
    (loop for spec in specs
          collect
          (destructuring-bind (snippet &key name locative arglist docstring)
              (ensure-list spec)
            (let ((pos (search snippet text)))
              (unless pos
                (error "Snippet ~S not found in ~A." snippet pathname))
              (let ((op-name (extract-subform text pos 0 t)))
                (make-extract
                 :name (extract-plist-value text pos name 1 elisp-p)
                 :locative (or locative
                               (default-locative-for-op op-name syntax))
                 :arglist (extract-arglist-value text pos arglist 2 elisp-p)
                 :docstring (extract-plist-value text pos docstring 3 nil)
                 :file source-location-file
                 :file-position pos
                 :snippet snippet)))))))

(defun/auto write-define-docover-forms (extracts stream &key (package *package*)
                                       (include-source-location t))
  """Write DEFINE-DOCOVER forms for EXTRACTS (as returned by
  EXTRACT-DOCOVERS-FROM-FILE) to STREAM.

  An IN-PACKAGE form is written to STREAM first, then the
  DEFINE-DOCOVER forms are printed with *PACKAGE* bound to PACKAGE.

  If INCLUDE-SOURCE-LOCATION, include a :SOURCE-LOCATION argument with
  MAKE-SOURCE-LOCATION for entries with a file."""
  (with-standard-io-syntax
    (let ((*package* (find-package package))
          (*print-case* :downcase)
          (*print-pretty* t)
          (*print-right-margin* 78)
          (*print-readably* nil))
      (format stream ";;;; Auto-generated by PAX:GENERATE-DOCOVERS-FILE. ~
                      Do not edit.~%~%")
      (pprint `(in-package ,(make-symbol (package-name *package*))) stream)
      (terpri stream)
      (dolist (e extracts)
        (let ((arglist (extract-arglist e))
              (docstring (extract-docstring e))
              (file (and include-source-location (extract-file e))))
          (terpri stream)
          (pprint-logical-block (stream nil :prefix "(" :suffix ")")
            (format stream "~S (~S ~S)"
                    'define-docover (extract-name e) (extract-locative e))
            (pprint-indent :block 1 stream)
            (when arglist
              (pprint-newline :mandatory stream)
              (if (stringp arglist)
                  (progn
                    (format stream ":arglist ~S" arglist)
                    (pprint-newline :mandatory stream)
                    (format stream ":arglist-kind ~S" :string))
                  (progn
                    (format stream ":arglist '~S" arglist)
                    (pprint-newline :mandatory stream)
                    (format stream ":arglist-kind ~S" :ordinary))))
            (when docstring
              (pprint-newline :mandatory stream)
              (format stream ":docstring ~S" docstring))
            (when file
              (pprint-newline :mandatory stream)
              (write :source-location :stream stream)
              (write-char #\Space stream)
              (pprint-logical-block (stream nil :prefix "(" :suffix ")")
                (write 'make-source-location :stream stream)
                (pprint-indent :block 1 stream)
                (pprint-newline :fill stream)
                (format stream ":file-position ~S" (namestring file))
                (pprint-newline :fill stream)
                (format stream ":position ~D" (extract-file-position e))
                (when (extract-snippet e)
                  (pprint-newline :fill stream)
                  (format stream ":snippet ~S" (extract-snippet e)))))))
        (terpri stream)))))

(defun/auto generate-docovers-file (source-file output-file specs
                                   &key (syntax :auto)
                                   (read-package nil read-package-p)
                                   (source-location-file
                                    nil source-location-file-p)
                                   (write-package *package*)
                                   (include-source-location t))
  """Extract definitions from SOURCE-FILE according to SPECS and
  write DEFINE-DOCOVER forms to OUTPUT-FILE. Return the number of
  definitions written.

  See EXTRACT-DOCOVERS-FROM-FILE and WRITE-DEFINE-DOCOVER-FORMS for the
  descriptions of the arguments."""
  (let ((extracts (apply #'extract-docovers-from-file
                         source-file specs
                         :syntax syntax
                         (append (when read-package-p
                                   (list :package read-package))
                                 (when source-location-file-p
                                   (list :source-location-file
                                         source-location-file))))))
    (with-open-file (out output-file
                         :direction :output
                         :if-exists :supersede
                         :if-does-not-exist :create)
      (write-define-docover-forms extracts out
                                 :package write-package
                                 :include-source-location
                                 include-source-location))
    (length extracts)))

(defun infer-package-from-text (text)
  (let ((pos (or (search "(in-package" text)
                 (search "(cl:in-package" text))))
    (when pos
      (let* ((*package* (find-package :keyword))
             (package-name (extract-subform text pos 1 nil)))
        (find-package package-name)))))

(defun extract-plist-value (text pos plist default-index default-as-string)
  (destructuring-bind (&key (index default-index) (as-string default-as-string)
                       value)
      plist
    (or value (when index
                (extract-subform text pos index as-string)))))

(defun extract-arglist-value (text pos plist default-index default-as-string)
  (destructuring-bind (&key (index default-index)
                       (as-string default-as-string)
                       value)
      plist
    (let ((val (or value (when index
                           (extract-subform text pos index as-string)))))
      (cond ((null val) nil)
            (as-string (strip-outer-parens val))
            (t (ensure-list val))))))

(defun strip-outer-parens (str)
  (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) str)))
    (if (and (>= (length s) 2)
             (char= (char s 0) #\()
             (char= (char s (1- (length s))) #\)))
        (subseq s 1 (1- (length s)))
        s)))

;;; Assuming TEXT has #\( at POS, extract the subform at
;;; SUBFORM-INDEX. If AS-STRING-P, return its trimmed source
;;; substring; otherwise READ and return it as a Lisp object.
(defun extract-subform (text pos subform-index as-string-p)
  (when (and (< pos (length text))
             (char= (char text pos) #\())
    (let ((pkg *package*)
          (offset (1+ pos)))
      (with-standard-io-syntax
        (let ((*package* pkg)
              (*read-suppress* t)
              (*read-eval* nil))
          (with-input-from-string (stream text :start offset)
            (dotimes (i subform-index)
              (let ((ch (peek-char t stream nil)))
                (when (or (null ch) (char= ch #\)))
                  (return-from extract-subform nil))
                (read stream)))
            (let ((ch (peek-char t stream nil)))
              (when (or (null ch) (char= ch #\)))
                (return-from extract-subform nil))
              (let ((start (+ offset (file-position stream))))
                (if as-string-p
                    (progn
                      (read stream)
                      (string-trim
                       '(#\Space #\Tab #\Newline #\Return #\Page)
                       (subseq text start
                               (+ offset (file-position stream)))))
                    (let ((*read-suppress* nil))
                      (read stream)))))))))))

(defun default-locative-for-op (op syntax)
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) op))
         (colon (position #\: trimmed :from-end t))
         (bare (if colon (subseq trimmed (1+ colon)) trimmed))
         (key (string-downcase bare)))
    (ecase syntax
      (:elisp
       (cond ((member key '("defun" "defsubst" "cl-defun") :test #'string=)
              'elisp-function)
             ((member key '("defmacro" "cl-defmacro") :test #'string=)
              'elisp-macro)
             ((member key '("defvar" "defconst" "defcustom") :test #'string=)
              'elisp-variable)
             (t
              (error "Cannot infer Elisp locative for operator ~S." op))))
      (:cl
       (cond ((string= key "defun") 'function)
             ((string= key "defmacro") 'macro)
             ((string= key "defgeneric") 'generic-function)
             ((string= key "defmethod") 'method)
             ((member key '("defvar" "defparameter") :test #'string=)
              'variable)
             ((string= key "defconstant") 'constant)
             ((string= key "deftype") 'type)
             ((string= key "defclass") 'class)
             ((string= key "defstruct") 'structure)
             ((string= key "define-condition") 'condition)
             ((member key '("defpackage" "define-package") :test #'string=)
              'package)
             (t
              (error "Cannot infer CL locative for operator ~S." op)))))))

#+nil
(extract-docovers-from-file
 (asdf:system-relative-pathname :mgl-pax "src/mgl-pax.el")
 '(("(defun mgl-pax-document (")
   ("(defcustom mgl-pax-browser-function "
    :arglist (:index 2)
    :docstring (:index 3))))

#+nil
(generate-docovers-file
 (asdf:system-relative-pathname :mgl-pax "src/mgl-pax.el")
 (asdf:system-relative-pathname :mgl-pax "src/document/elisp-docovers.lisp")
 '(("(defun mgl-pax-document (")
   ("(defun mgl-pax-apropos (")
   ("(defvar mgl-pax-browser-function " :arglist nil :docstring 3))
 :recorded-source-file "src/mgl-pax.el")
