(in-package :mgl-pax)

(in-readtable pythonic-string-syntax)


;;;; Lazy doc definitions
;;;;
;;;; A "doc" here is a SECTION, GLOSSARY-TERM or CONCEPT (but not
;;;; NOTE), which are implemented as variables. PAX recognizes as lazy
;;;; doc definitions variables whose value is of the form
;;;;
;;;;   ((:%PAX-LAZY-DOC <NAME> <KIND> <LOADER-FN>) . <PAYLOAD>)
;;;;
;;;; upon accessing them (with DREF:LOCATE and DREF:RESOLVE),
;;;; LOADER-FN is APPLYd to PAYLOAD. LOADER-FN's job is to redefine
;;;; the variable as a normal PAX construct (e.g. with
;;;; PAX:DEFSECTION).
;;;;
;;;; NAME is the name of the variable holding the value, and KIND is
;;;; :SECTION, :GLOSSARY-TERM, :CONCEPT or :NOTE.
;;;;
;;;; This is experimental and definitely not public. SBCL's SB-MANUAL
;;;; contrib uses it to avoid a hard dependency on PAX but make use of
;;;; PAX if it's loaded.
;;;;
;;;; SB-MANUAL has its own dummy DEFSECTION implementation, which just
;;;; sets the variable NAME to the (DEFSECTION <NAME> ...) defining
;;;; form itself plus the :%PAX-LAZY-DOC metadata. Its LOADER-FN
;;;; substitutes some symbols in this form with their PAX equivalents
;;;; (e.g. SB-MANUAL::DEFSECTION becomes PAX:DEFSECTION,
;;;; SB-MANUAL::MACRO becomes DREF:MACRO) and EVALs the resulting
;;;; form, which sets NAME to a normal PAX doc object.

(defun lazy-doc-p (object kind)
  (and (consp object)
       (consp (car object))
       (eq (caar object) :%pax-lazy-doc)
       (or (null kind)
           (eq kind (third (first object))))))

(defun lazy-doc-name (lazy)
  (second (first lazy)))

(defun proper-lazy-doc-name-p (object kind)
  (and (symbolp object)
       (boundp object)
       (let ((value (symbol-value object)))
         (and (lazy-doc-p value kind)
              (eq (lazy-doc-name value) object)))))

(defun locate-lazy-doc (list kind dref-class locative-type)
  (unless (and (lazy-doc-p list kind)
               (proper-lazy-doc-name-p (lazy-doc-name list) kind))
    (locate-error))
  (make-instance dref-class :name (lazy-doc-name list)
                 :locative locative-type))

(defun resolve-lazy-doc (lazy dref)
  (destructuring-bind ((marker name locative fn) &rest payload) lazy
    (declare (ignore marker locative))
    (apply fn name payload))
  (let ((new (symbol-value (dref-name dref)))
        (expected-type (dref-locative-type dref)))
    (assert (typep new expected-type) ()
            "~@<Lazy loaded ~S for ~S, got ~S, which is not a ~S.~:@>"
            lazy dref new expected-type)
    new))

(defmacro define-lazy-locate-and-resolve
    (locative-type (kind dref-class proper-name-p name-fn))
  `(progn
     (define-locator ,locative-type ((list list))
       (locate-lazy-doc list ,kind ',dref-class ',locative-type))

     (defun ,proper-name-p (symbol)
       (and (symbolp symbol)
            (boundp symbol)
            (let ((value (symbol-value symbol)))
              (and (typep value ',locative-type)
                   (eq (,name-fn value) symbol)))))

     (define-locator ,locative-type ((object ,locative-type))
       (let ((name (,name-fn object)))
         (unless (and (symbolp name)
                      (boundp name)
                      (eq (symbol-value name) object))
           (locate-error))
         (make-instance ',dref-class :name name :locative ',locative-type)))

     (define-lookup ,locative-type (symbol locative-args)
       (unless (or (,proper-name-p symbol)
                   (proper-lazy-doc-name-p symbol ,kind))
         (locate-error))
       (make-instance ',dref-class :name symbol :locative ',locative-type))

     (defmethod resolve* ((dref ,dref-class))
       (let ((value (symbol-value (dref-name dref))))
         (if (lazy-doc-p value ,kind)
             (resolve-lazy-doc value dref)
             value)))))


;;;; SECTION locative

(define-locative-type section (variable)
  "Refers to a [SECTION][class] defined by DEFSECTION.

  SECTION is EXPORTABLE-LOCATIVE-TYPE-P but not exported by
  default (see EXPORTABLE-REFERENCE-P).")

(define-lazy-locate-and-resolve section
    (:section section-dref proper-section-name-p section-name))

(defmethod docstring* ((dref section-dref))
  nil)


;;;; GLOSSARY-TERM locative

(defun glossary-term-title-or-name (glossary-term)
  (or (glossary-term-title glossary-term)
      (prin1-to-string (glossary-term-name glossary-term))))

(defmethod print-object ((glossary-term glossary-term) stream)
  (print-unreadable-object (glossary-term stream :type t)
    (format stream "~a" (glossary-term-name glossary-term))))

(define-locative-type glossary-term (variable)
  "Refers to a [GLOSSARY-TERM][class] defined by DEFINE-GLOSSARY-TERM.

  GLOSSARY-TERM is EXPORTABLE-LOCATIVE-TYPE-P but not exported by
  default (see EXPORTABLE-REFERENCE-P).")

(define-lazy-locate-and-resolve glossary-term
    (:glossary-term glossary-term-dref
     proper-glossary-term-name-p glossary-term-name))

(defmethod docstring* ((dref glossary-term-dref))
  (glossary-term-docstring (resolve dref)))


;;;; CONCEPT locative

(defmethod print-object ((concept concept) stream)
  (print-unreadable-object (concept stream :type t)
    (format stream "~a" (concept-name concept))))

(define-locative-type concept (variable)
  "Refers to a named group of @CONCEPT-KEYs defined by DEFINE-CONCEPT
  for multiplexing its keys to definitions that link to it in their
  docstrings. See @INDEXING-CONCEPTS for more.

  CONCEPT is EXPORTABLE-LOCATIVE-TYPE-P but not exported by
  default (see EXPORTABLE-REFERENCE-P).

  CONCEPTs have no ARGLIST or DOCSTRING.")

(define-lazy-locate-and-resolve concept
    (:concept concept-dref proper-concept-name-p concept-name))

(defmethod docstring* ((dref concept-dref))
  nil)


;;;; NOTE locative

(define-locative-type note ()
  "Refers to named notes defined by the NOTE macro.

  When @GENERATING-DOCUMENTATION, if a single link would be made to a
  NOTE (be it either a @SPECIFIC-LINK or an unambiguous
  @UNSPECIFIC-LINK), then the NOTE's DOCSTRING is included as if with
  the DOCSTRING locative.

  NOTE is EXPORTABLE-LOCATIVE-TYPE-P but not exported by default (see
  EXPORTABLE-REFERENCE-P).")

(define-lookup note (name locative-args)
  (unless (and (symbolp name)
               (symbol-package name)
               (definition-property (xref name 'note) 'note))
    (locate-error))
  (make-instance 'note-dref :name name :locative 'note))


;;;;; GO locative

(define-pseudo-locative-type (go (name locative)) ()
  """Redirects to a definition in the context of the DREF::@REFERENCE
  designated by NAME and LOCATIVE. This PSEUDO locative is intended for
  things that have no explicit global definition.

  As an example, consider this part of a hypothetical documentation of
  CLOS:

      (defsection @clos ()
        (defmethod macro)
        (call-next-method (go (defmethod macro))))

  The GO reference above exports the symbol CALL-NEXT-METHOD and also
  produces a terse redirection message in the documentation.

  RESOLVE, ARGLIST, DOCSTRING, DOCTITLE, and SOURCE-LOCATION return
  the corresponding value(s) for the embedded reference."""
  (defclass go-dref ()
    ((redirect :initarg :redirect :reader redirect*))))

(define-lookup go (name locative-args)
  (destructuring-bind ((go-name go-locative)) locative-args
    (make-instance 'go-dref :name name
                   :locative `(go (,go-name ,go-locative))
                   :redirect (dref go-name go-locative))))

;;; Delegate all known extension methods. For GO definitions to
;;; automatically work with other operations, another approach would
;;; be needed.

(defmethod resolve* ((dref go-dref))
  (resolve* (redirect* dref)))

(defmethod arglist* ((dref go-dref))
  (arglist* (redirect* dref)))

(defmethod docstring* ((dref go-dref))
  (docstring* (redirect* dref)))

(defmethod doctitle* ((dref go-dref))
  (doctitle* (redirect* dref)))

(defmethod source-location* ((dref go-dref))
  (source-location (redirect* dref)))


;;;; URL locative

(define-pseudo-locative-type (url url-string &key title) ()
  """This pseudo locative is intended for use in docstrings, in which
  case it simply links to URL-STRING.

      "[CAR](https://metaspec.dev/f_car.html)"

  is equivalent to

      "[CAR][clhs]"

  if *DOCUMENT-HYPERSPEC-ROOT* is `"https://metaspec.dev"`.

  TITLE is the title (or label) of the link (the stuff that goes
  between `<a>` and `</a>` in HTML). This is returned by DOCTITLE on a
  URL DREF.

  URL is most often used within an OR locative to provide a fallback
  and it has no ARGLIST, DOCSTRING, or SOURCE-LOCATION.""")

(define-lookup url (name locative-args)
  (make-instance 'url-dref :name name :locative `(url ,@locative-args)))

(defmethod map-definitions-of-name (fn name (locative-type (eql 'url)))
  (declare (ignorable fn name)))

(defmethod map-definitions-of-type (fn (locative-type (eql 'url)))
  (declare (ignorable fn)))

(defmethod doctitle* ((dref url-dref))
  (destructuring-bind (url-string &key title) (dref-locative-args dref)
    (declare (ignore url-string))
    title))


;;;;; OR locative

(define-pseudo-locative-type (or &rest locatives) ()
  """This is a fallback mechanism for linking in docstrings.
  Attempts to look up a definition outside DOCUMENT calls signal a
  LOCATE-ERROR.

  LOCATIVES is a list of locative forms and strings. If a string is
  encountered, the locative is read from it in the :KEYWORD
  package (with errors ignored).

  The following links to the `FOO` function, or if that's not
  possible, it links to `lisp.org`:

      [foo][(or function (url "http://lisp.org"))]

  OR pairs the name (e.g. `FOO` above) with each of LOCATIVES until it
  finds a name / locative pair that refers to a @POSSIBLY-LINKABLE
  definition.

  Tips:

  - Use the GO locative to override the name.

  - If a long, unwieldy OR link repeats, factor it out with NOTE.

  - Put a DISLOCATED locative at the end of an OR to suppress
    UNRESOLVABLE-REFLINK warnings.

  RESOLVE, ARGLIST, DOCSTRING, DOCTITLE, and SOURCE-LOCATION return
  the corresponding value(s) for the first match."""
  (defclass or-dref ()
    ((redirect :initarg :redirect :reader redirect*))))

(declaim (ftype function possibly-linkable-p))

(define-lookup or (name locative-args)
  (unless (boundp '*targets*)
    (locate-error "The ~S locative is only meaningful in docstrings." 'or))
  (dolist (arg locative-args (locate-error))
    (let ((locative (if (stringp arg)
                        (read-or-clause arg)
                        arg)))
      (let ((redirect (dref name locative nil)))
        (when (and redirect (possibly-linkable-p redirect))
          (return (make-instance 'or-dref :name name
                                 :locative `(or ,@locative-args)
                                 :redirect redirect)))))))

(defun read-or-clause (string)
  (with-standard-io-syntax*
    (let ((*package* (find-package :keyword)))
      (ignore-errors (read-from-string string)))))

(defmethod map-definitions-of-name (fn name (locative-type (eql 'or)))
  (declare (ignorable fn name)))

(defmethod map-definitions-of-type (fn (locative-type (eql 'or)))
  (declare (ignorable fn)))

;;; Delegate all known extension methods. For OR definitions to
;;; automatically work with other operations, another approach would
;;; be needed.

(defmethod resolve* ((dref or-dref))
  (resolve* (redirect* dref)))

(defmethod arglist* ((dref or-dref))
  (arglist* (redirect* dref)))

(defmethod docstring* ((dref or-dref))
  (docstring* (redirect* dref)))

(defmethod doctitle* ((dref or-dref))
  (doctitle* (redirect* dref)))

(defmethod source-location* ((dref or-dref))
  (source-location (redirect* dref)))


;;;; DOCOVER locative

(define-locative-type (docover locative) ()
  """Refers to a documentation override defined with DEFINE-DOCOVER.

  When @GENERATING-DOCUMENTATION, ARGLIST, DOCSTRING, DOCTITLE, and
  SOURCE-LOCATION return the properties specified in DEFINE-DOCOVER,
  falling back to the real definition of NAME and LOCATIVE if present.
  DOCOVER definitions are documented with
  DOCUMENT-OBJECT* `(method (dref t))`.

  Outside the documentation generation process, ARGLIST, DOCSTRING,
  and DOCTITLE return NIL, while SOURCE-LOCATION returns the source
  location of the corresponding DEFINE-DOCOVER form.

  In DEFSECTION, `(NAME (DOCOVER LOCATIVE))` behaves like `(NAME
  LOCATIVE)` except that NAME is never exported (because DOCOVER is
  not EXPORTABLE-LOCATIVE-TYPE-P).

  DOCOVER definitions do not RESOLVE."""
  (defclass docover-dref ()
    ((redirect :initarg :redirect :reader redirect*))))

(define-lookup docover (name locative-args)
  (let ((locative (first locative-args)))
    (unless (find-docover name locative)
      (locate-error))
    (make-instance 'docover-dref :name name
                   :locative `(docover ,locative)
                   :redirect (dref name locative nil))))

(defmethod map-definitions-of-name (fn name (locative-type (eql 'docover)))
  (dolist (entry (gethash name *docovers*))
    (funcall fn (dref name `(docover ,(first entry))))))

(defmethod map-definitions-of-type (fn (locative-type (eql 'docover)))
  (maphash (lambda (name entries)
             (dolist (entry entries)
               (funcall fn (dref name `(docover ,(first entry))))))
           *docovers*))

(defun docover-properties (dref)
  (cddr (find-docover (dref-name dref) (first (dref-locative-args dref)))))

(defmacro docover-property (dref indicator &optional default-form)
  (let ((value (gensym "VALUE")))
    `(let ((,value (getf (docover-properties ,dref) ,indicator '%not-there)))
       (if (eq ,value '%not-there)
           ,default-form
           ,value))))

(defmethod arglist* ((dref docover-dref))
  (when (documentingp)
    (values (docover-property dref :arglist
                             (when-let (redirect (redirect* dref))
                               (arglist redirect)))
            (docover-property dref :arglist-kind
                             (when-let (redirect (redirect* dref))
                               (nth-value 1 (arglist redirect)))))))

(defmethod docstring* ((dref docover-dref))
  (when (documentingp)
    (values (docover-property dref :docstring
                             (when-let (redirect (redirect* dref))
                               (docstring redirect)))
            (docover-property dref :docstring-package
                             (when-let (redirect (redirect* dref))
                               (nth-value 1 (docstring redirect)))))))

(defmethod doctitle* ((dref docover-dref))
  (when (documentingp)
    (docover-property dref :doctitle
                     (when-let (redirect (redirect* dref))
                       (doctitle redirect)))))

(defmethod source-location* ((dref docover-dref))
  (if (documentingp)
      (docover-property dref :source-location
                       (when-let (redirect (redirect* dref))
                         (source-location redirect)))
      (when-let (srcloc-fn (second
                            (find-docover (dref-name dref)
                                         (first (dref-locative-args dref)))))
        (funcall srcloc-fn))))

(defmethod dref-document-princ-name-p ((dref docover-dref))
  (docover-property dref :princ-name))

(defmethod dref-document-locative ((dref docover-dref))
  (first (dref-locative-args dref)))

(defun locate-or-docover (object &optional (errorp t))
  (let ((dref (locate object nil)))
    (or dref
        (when (typep object 'xref)
          (dref (xref-name object) `(docover ,(xref-locative object))
                nil))
        (when errorp
          (let ((dref::*locating-object* object))
            (locate-error))))))

(defun dref-or-docover (name locative &optional (errorp t))
  (locate-or-docover (xref name locative) errorp))


;;;; DISLOCATED locative

(define-pseudo-locative-type dislocated ()
  "Refers to a name in a non-specific context. Useful for
  suppressing @UNSPECIFIC-AUTOLINKing and warnings when
  @SPECIFIC-LINKing with the OR locative. For example, if there is a
  function called `FOO` then

      `FOO`

  will be linked (if *DOCUMENT-LINK-CODE*) to its definition. However,

      [`FOO`][dislocated]

  will not be. With a DISLOCATED locative, LOCATE always succeeds.
  Also see @ESCAPING-AUTOLINKING.

  DISLOCATED references do not RESOLVE.")

(define-lookup dislocated (name locative-args)
  (make-instance 'dislocated-dref :name name :locative 'dislocated))

(defmethod map-definitions-of-name (fn name (locative-type (eql 'dislocated)))
  (declare (ignorable fn name)))

(defmethod map-definitions-of-type (fn (locative-type (eql 'dislocated)))
  (declare (ignorable fn)))


;;;; ARGUMENT locative

(define-pseudo-locative-type argument ()
  """An alias for [DISLOCATED][locative], allowing one to refer to an
  argument of a macro without accidentally linking to a class that has
  the same name as that argument. In the following example,
  [FORMAT][dislocated] may link to CL:FORMAT (if we generated
  documentation for it):

  ```
  "See FORMAT in DOCUMENT."
  ```

  Since ARGUMENT is a locative, we can prevent that linking by writing:

  ```
  "See the FORMAT argument of DOCUMENT."
  ```

  ARGUMENT references do not RESOLVE.""")

(defvar *local-definitions* ())

(defun find-local-definition (xref)
  (find xref *local-definitions* :test #'xref=))

(define-lookup argument (symbol locative-args)
  (if (find-local-definition (xref symbol 'argument))
      (make-instance 'dref :name symbol :locative 'argument)
      (locate-error)))

(defmethod map-definitions-of-name (fn name (locative-type (eql 'argument)))
  (declare (ignorable fn name))
  (when-let (dref (dref name 'argument nil))
    (funcall fn dref))
  nil)

(defmethod map-definitions-of-type (fn (locative-type (eql 'argument)))
  (declare (ignorable fn))
  (dolist (dref *local-definitions*)
    (when (eq (dref-locative-type dref) 'argument)
      (funcall fn dref)))
  nil)


;;;; DOCSTRING

(define-pseudo-locative-type docstring ()
  "[translate-docstring-links function][docstring]

  There is no way to LOCATE DOCSTRINGs, so nothing to RESOLVE either.")

(define-lookup docstring (symbol locative-args)
  (declare (ignore symbol))
  (locate-error "DOCSTRING can never be located."))


;;;; INCLUDE locative

(define-pseudo-locative-type (include source &key line-prefix header footer
                                      header-nl footer-nl)
    ()
  """This PSEUDO locative refers to a region of a file. SOURCE can be a
  [STRING][type] or a [PATHNAME][type], in which case the whole file
  is being pointed to, or it can explicitly supply START, END
  locatives. INCLUDE is typically used to include non-lisp files in
  the documentation (say Markdown or Elisp as in the next example) or
  regions of Lisp source files. This can reduce clutter and
  duplication.

  ```
  (defsection @example-section ()
    (mgl-pax.el (include #.(asdf:system-relative-pathname
                            :mgl-pax "src/mgl-pax.el")
                         :header-nl "```elisp" :footer-nl "```"))
    (foo-example (include (:start (dref-ext:make-source-location function)
                           :end (dref-ext:source-location-p function))
                          :header-nl "```"
                          :footer-nl "```")))
  ```

  In the above example, when documentation is generated, the entire
  `src/mgl-pax.el` file is included in the Markdown output surrounded
  by the strings given as HEADER-NL and FOOTER-NL. The documentation
  of `FOO-EXAMPLE` will be the region of the file from the
  SOURCE-LOCATION of the START reference (inclusive) to the
  SOURCE-LOCATION of the END reference (exclusive). If only one of
  START and END is specified, then they default to the beginning and
  end of the file, respectively.

  Since START and END are literal references, pressing `\\M-.` on
  `PAX.EL` will open the `src/mgl-pax.el` file and put the cursor on
  its first character. `\\M-.` on `FOO-EXAMPLE` will go to the source
  location of the `FOO` function.

  With the LAMBDA locative, one can specify positions in arbitrary
  files.

  - __SOURCE__ is either an absolute pathname designator or a list
    matching the [destructuring lambda list][clhs] `(&KEY START END)`,
    where START and END must be NIL or `(<NAME> <LOCATIVE>)`
    lists (not evaluated) like a DEFSECTION entry. Their
    SOURCE-LOCATIONs constitute the bounds of the region of the file
    to be included. Note that the file of the source location of START
    and END must be the same. If SOURCE is a pathname designator, then
    it must be absolute so that the locative is context independent.

  - __LINE-PREFIX__, if specified, is a string that's prepended to
    each line included in the documentation. For example, a string of
    four spaces makes Markdown think it's a code block.

  - __HEADER__ and __FOOTER__, if non-NIL, are printed before and
    after the included string.

  - __HEADER-NL__ and __FOOTER-NL__ are like the previous but are
    printed between two FRESH-LINE calls.

  INCLUDE is not EXPORTABLE-LOCATIVE-TYPE-P, and INCLUDE references do
  not RESOLVE.""")

(define-lookup include (name locative-args)
  (make-instance 'include-dref
                 :name name
                 :locative (cons 'include locative-args)))

(define-condition include-error (error condition-context-mixin)
  ((format-control :initarg :format-control :reader format-control)
   (format-args :initarg :format-args :reader format-args))
  (:report (lambda (condition stream)
             (format stream "~@<~?~:@>" (format-control condition)
                     (format-args condition)))))

(defun include-error (format-control &rest format-args)
  (error 'include-error :format-control format-control
         :format-args format-args))

;;; Return the filename plus the START, END source locations of the
;;; region to be included.
(defun include-region (source)
  (cond ((or (stringp source) (pathnamep source))
         (unless (uiop/pathname:absolute-pathname-p source)
           (include-error "Pathnames given as the SOURCE argument of the ~
                          INCLUDE locative must be absolute, but ~S is not."
                          source))
         (values source nil nil))
        ((and source (listp source))
         (destructuring-bind (&key start end) source
           (let ((start* (when start
                           (source-location (section-entry-to-xref start))))
                 (end* (when end
                         (source-location (section-entry-to-xref end)))))
             (when start
               (check-source-location start start*))
             (when end
               (check-source-location end end*))
             (let ((start-file (when start* (source-location-file start*)))
                   (end-file (when end* (source-location-file end*))))
               (when (and start* end*
                          (string/= (namestring (truename start-file))
                                    (namestring (truename end-file))))
                 (include-error
                  "~S starts in file ~S and ends in another file ~S."
                  'include start-file end-file))
               (let ((file (or start-file end-file)))
                 (unless file
                   (include-error "No file specified."))
                 (values file start* end*))))))
        (t
         (include-error "Malformed ~S ~S." 'include 'source source))))

(defun check-source-location (ref location)
  (unless (source-location-p location)
    (include-error "~S of ~S is ~S, which is not SOURCE-LOCATION-P."
                   'source-location ref location)))

(defmethod source-location* ((dref include-dref))
  (handler-case
      (multiple-value-bind (file start-location)
          (include-region (first (dref-locative-args dref)))
        (or start-location
            (make-source-location :file file)))
    (include-error (c)
      `(:error ,(princ-to-string c)))))


;;;; CLHS locative

(define-pseudo-locative-type (clhs &optional nested-locative) ()
  """Refers to definitions, glossary entries, sections, issues and
  issue summaries in the Common Lisp HyperSpec. These have no source
  location so @M-. will not work. What works is linking in
  documentation, including @BROWSING-LIVE-DOCUMENTATION. The generated
  links are relative to *DOCUMENT-HYPERSPEC-ROOT*. Explicit CLHS links
  are not subject to *DOCUMENT-LINK-TO-HYPERSPEC*. All matching is
  case-insensitive.

  - *definitions*:

      - `[FUNCTION][(clhs class)]` /RENDERS-AS [FUNCTION][(clhs class)]

          `(CLHS CLASS)` is a _fully specified locative_. These link
          to the only definition in the HyperSpec if any.

      - `[PPRINT][clhs]` /RENDERS-AS [PPRINT][clhs]

          CLHS is an _underspecified CLHS locative_. In the above
          example, `\\PPRINT` has only one definition in the spec, so
          we get a link to that.

      - `[FUNCTION][clhs]` /RENDERS-AS [FUNCTION][clhs]

          On the other hand, `\\FUNCTION` names a [special
          operator][function (clhs macro)] and a [system class][
          function (clhs class)] among other things, so the link goes
          to the disambiguation page.

      > /NOTE The above explicit links are typically unnecessary as
      > DOCUMENT will produce the same link for e.g. `\\PPRINT`,
      > `[PPRINT][function]`, or `[PPRINT][]` if
      > *DOCUMENT-LINK-TO-HYPERSPEC* is non-NIL and the PPRINT
      > function in the running Lisp is not @LINKABLE. When
      > @BROWSING-LIVE-DOCUMENTATION, a slight difference is that
      > everything is linkable, so using the CLHS link bypasses the
      > page with the definition in the running Lisp.

  - *glossary terms*:

      - `[lambda list][(clhs glossary-term)]` /RENDERS-AS
        [lambda list][(clhs glossary-term)]

  - *issues*:

      - `[ISSUE:AREF-1D][clhs]` /RENDERS-AS [ISSUE:AREF-1D][clhs]

      - `[ISSUE:AREF-1D][(clhs section)]` /RENDERS-AS
        [ISSUE:AREF-1D][(clhs section)]

  - *issue summaries*:

      - `[SUMMARY:AREF-1D][clhs]` /RENDERS-AS [SUMMARY:AREF-1D][clhs]

      - `[SUMMARY:AREF-1D][(clhs section)]` /RENDERS-AS
        [SUMMARY:AREF-1D][(clhs section)]

      Since these summary ids are not particularly reader friendly,
      the anchor text of a @SPECIFIC-REFLINK-WITH-TEXT may be used:

      `[see this][SUMMARY:CHARACTER-PROPOSAL:2-6-5 (clhs section)]`
      /RENDERS-AS [see this][ SUMMARY:CHARACTER-PROPOSAL:2-6-5 (clhs
      section)].

      > /NOTE When *DOCUMENT-HYPERSPEC-ROOT* is a :METASPEC, which
      > lacks summary pages, issue summaries link to the issue page.

  - *sections*:

      - `[3.4][clhs]` or `[3.4][(clhs section)]` /RENDERS-AS [3.4][clhs]

          These are string matches against the section number as a
          string.

      - `[lambda lists][clhs]` /RENDERS-AS [Lambda Lists][clhs]

          With the locative CLHS (where `\\SECTION` is not specified
          explicitly), the name must match the section title.

      - `[lambda li][(clhs section)]` /RENDERS-AS [lambda li][(clhs
        section)]

          With the locative `(CLHS SECTION)`, the first section in the
          spec whose title has the given name as a substring starting
          at a word boundary is linked to.

      - `[~c][clhs]` /RENDERS-AS [~c][clhs]

          [Format directives][(clhs glossary-term)] are aliases of the
          sections describing them. Thus, `[~c][clhs]` is equivalent
          to `[22.3.1.1][clhs]` and `[Tilde C: Character][clhs]`. The
          full list is [*format-directive-alias-links*
          variable][docstring].

      - `[#.][clhs]` /RENDERS-AS [#.][clhs]

          Similarly, [reader macro][clhs] characters are aliases of
          the sections describing them. The full list is
          [*reader-macro-alias-links* variable][docstring].

      - `[loop:for][clhs]` /RENDERS-AS [loop:for][clhs]

          [Loop keywords][(clhs glossary-term)] have aliases to the
          sections describing them. For example, the strings
          `loop:for`, `for` and `:for` are aliases of CLHS `6.1.2.1`.
          The `loop:*` aliases are convenient for completion at the
          prompt when @BROWSING-LIVE-DOCUMENTATION, while the other
          aliases are for defaulting to buffer contents.

  As the above examples show, the NESTED-LOCATIVE argument of the CLHS
  locative may be omitted. In that case, definitions, glossary terms,
  issues, issue summaries, and sections are considered in that order.

  All examples so far used @REFLINKs. @AUTOLINKing also works if the
  @NAME is marked up as code or is [codified][ @codification] (e.g. in
  `COS clhs` /RENDERS-AS COS clhs).

  As mentioned above, `\\M-.` does not do anything over CLHS
  references. Slightly more usefully, the [live documentation
  browser][@browsing-live-documentation] understands CLHS links, so
  one can enter inputs like `3.4 clhs`, `"lambda list" clhs` or
  `error (clhs function)`.

  CLHS references do not RESOLVE."""
  ;; For SUBSTITUTE-CLHS-FOR-MISSING-STANDARD-DEFINITION
  (defclass clhs-dref ()
    ((explicit-p :initform nil :accessor clhs-dref-explicit-p))))

(defvar *clhs-force-exact-match* nil)

(define-lookup clhs (name locative-args)
  (or (let ((name-string (if (stringp name)
                             name
                             (princ-to-string name))))
        (flet ((glossary-term? ()
                 (let ((id (find-hyperspec-glossary-entry-id name-string)))
                   (when id
                     (make-instance 'clhs-dref
                                    :name id
                                    :locative '(clhs glossary-term)))))
               (issue-or-section? (&optional (match-title :word-prefix))
                 (when *clhs-force-exact-match*
                   (setq match-title :exact))
                 (or (let ((id (find-hyperspec-issue-id name-string)))
                       (when id
                         (make-instance 'clhs-dref
                                        :name id
                                        :locative '(clhs section))))
                     (let ((id (find-hyperspec-section-id
                                name-string :match-title match-title)))
                       ;; ex clhs
                       (when id
                         (make-instance 'clhs-dref
                                        :name id
                                        :locative '(clhs section))))))
               (definition? ()
                 (multiple-value-bind (url nested-locative)
                     (find-hyperspec-definition-url name locative-args)
                   (when url
                     (if (eq 'go (locative-type nested-locative))
                         (dref name nested-locative)
                         (make-instance 'clhs-dref
                                        :name name
                                        :locative (if nested-locative
                                                      `(clhs ,nested-locative)
                                                      'clhs)))))))
          (cond ((equal locative-args '(glossary-term))
                 (glossary-term?))
                ((equal locative-args '(section))
                 (issue-or-section?))
                ((endp locative-args)
                 (or (definition?)
                     (glossary-term?)
                     (issue-or-section? :exact)))
                (t
                 (definition?)))))
      (locate-error)))

(defmethod map-definitions-of-name (fn name (locative-type (eql 'clhs)))
  (cond ((symbolp name)
         (loop for locative in (hyperspec-locatives-for-name name)
               ;; LOCATIVE NIL is for *HYPERSPEC-DISAMBIGUATIONS*.
               do (when locative
                    (funcall fn (dref name `(clhs ,locative))))))
        (t
         (when-let (dref (dref name '(clhs glossary-term) nil))
           (funcall fn dref))
         ;; (DREF "EX" 'CLHS) is a LOCATE-ERROR, but here we are
         ;; trying (DREF "EX" '(CLHS SECTION)), which matches a
         ;; :WORD-PREFIX in the title "Language Extensions". This is
         ;; fine when the user explicitly specifies (CLHS SECTION),
         ;; but here SECTION is just one of the things we try, so
         ;; reduce noise by requiring an exact match.
         (let ((*clhs-force-exact-match* t))
           (when-let (dref (dref name '(clhs section) nil))
             (funcall fn dref))))))

(defmethod map-definitions-of-type (fn (locative-type (eql 'clhs)))
  (flet ((foo (name locative)
           (funcall fn (dref name locative))))
    (loop for entry in *hyperspec-sections*
          do (dolist (x (rest entry))
               (cond ((stringp x)
                      (foo x '(clhs section)))
                     ((listp x)
                      (dolist (alias x)
                        (foo alias '(clhs section)))))))
    (dolist (term *hyperspec-glossary-entries*)
      (foo term '(clhs glossary-term)))
    (loop for entry in *hyperspec-issue-summaries*
          do (foo (first entry) '(clhs section)))
    (loop for entry in *hyperspec-issues*
          do (foo (first entry) '(clhs section)))
    :try-interned-symbols))

;;; For example, SINGLE-FLOAT is documented as a TYPE in the CLHS, but
;;; it may be implemented as a CLASS. This maps (SINGLE-FLOAT . CLASS)
;;; to corresponding CLHS DREF.
(defvar *more-specific-implementation-dref-to-clhs-dref*)

(defun init-clhs-dref ()
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (clhs-dref (dref-apropos nil :dtype '(and clhs (not (clhs section))
                                                  (not (clhs glossary-term)))))
      (let ((dref (dref (dref-name clhs-dref)
                        (first (dref-locative-args clhs-dref))
                        nil)))
        (when (and dref
                   (or (not (equal (dref-name dref)
                                   (dref-name clhs-dref)))
                       (not (equal (dref-locative dref)
                                   (first (dref-locative-args clhs-dref))))))
          (setf (gethash (dref-ht-key dref) ht) clhs-dref))))
    (setq *more-specific-implementation-dref-to-clhs-dref* ht)))

(defun clhs-dref (name locative)
  (unless (boundp '*more-specific-implementation-dref-to-clhs-dref*)
    (init-clhs-dref))
  (or
   ;; Pick off the impossible cases quickly, without calling DREF.
   (when (member (locative-type locative)
                 *hyperspec-definition-locative-types*)
     (dref name `(clhs ,locative) nil))
   (gethash (cons name locative)
            *more-specific-implementation-dref-to-clhs-dref*)))
