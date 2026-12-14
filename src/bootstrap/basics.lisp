;;;; After this file is loaded, the rest of PAX and XREF can be
;;;; written using DEFSECTION.

(in-package :mgl-pax)

;;; Should this remove docstrings of referenced things?
(defvar *discard-documentation-p* nil
  "The default value of DEFSECTION's DISCARD-DOCUMENTATION-P argument.
  One may want to set *DISCARD-DOCUMENTATION-P* to true before
  building a binary application.")

(defmacro defsection (name (&key (package '*package*) (readtable '*readtable*)
                            (export t) title link-title-to
                            (discard-documentation-p
                             *discard-documentation-p*)
                            concepts)
                      &body entries)
  "Define a documentation section and maybe export referenced symbols.
  A bit behind the scenes, a global variable with NAME is defined and
  is bound to a [SECTION][class] object. By convention, section names
  start with the character `@`. See also the SECTION locative and the
  @INTRODUCTION for an example.

  [check-section-entries function][docstring]

  [export-some-symbols function][docstring]

  - __TITLE__ is a string containing Markdown or NIL. If non-NIL, it
    determines the text of the heading in the generated output.

  - __LINK-TITLE-TO__ is a reference given as a `(NAME LOCATIVE)` pair
    or NIL, to which the heading will link when generating HTML. If
    not specified, the heading will link to its own anchor.

  - If __DISCARD-DOCUMENTATION-P__, ENTRIES will not be recorded to
    save memory.

  - __CONCEPTS__ is a list of concept names and @CONCEPT-KEYs, for
    which this section is a _primary source_. See @INDEXING-CONCEPTS."
  (check-section-entries entries name)
  (check-link-title-to link-title-to name)
  (check-concept-keys concepts 'section name)
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (when ,export
         (export-some-symbols ',name ',entries
                              ,(if (eq export t)
                                   package
                                   ;; This is a tentative feature,
                                   ;; currently undocumented.
                                   export))))
     (defparameter ,name
       (make-instance 'section
                      :name ',name
                      :package (find-package ,package)
                      :readtable ,readtable
                      :title ,title
                      :link-title-to ',link-title-to
                      :concepts ',concepts
                      :entries ',(and (not discard-documentation-p)
                                      (cons '%to-xref entries))))))

(defclass section ()
  ((name
    :initarg :name :reader section-name
    :documentation "The name of the global variable whose value is
    this SECTION object.")
   (package
    :initarg :package :reader section-package
    :documentation "*PACKAGE* will be bound to this package when
    generating documentation for this section.")
   (readtable
    :initarg :readtable :reader section-readtable
    :documentation "*READTABLE* will be bound to this when generating
    documentation for this section.")
   (title
    :initarg :title :reader section-title
    :documentation "A @TITLE or NIL. Used in generated
    documentation (see @MARKDOWN-OUTPUT) and is returned by DOCTITLE
    for SECTION objects and SECTION DREF::@DEFINITIONS.")
   ;; DEFSECTION's raw link-title-to argument. Translated to an XREF
   ;; by SECTION-LINK-TITLE-TO, which is defined later so that XREF
   ;; can depend on mgl-pax/basics.
   (%link-title-to :initform nil :initarg :link-title-to)
   (concepts :initform () :initarg :concepts :reader concept-keys*)
   ;; DEFSECTION's raw ENTRIES argument. See SECTION-ENTRIES.
   (%entries :initarg :entries))
  (:documentation "DEFSECTION stores its NAME, TITLE, [PACKAGE][type],
  [READTABLE][type] and ENTRIES arguments in [SECTION][class]
  objects."))

(defmethod print-object ((section section) stream)
  (print-unreadable-object (section stream :type t)
    (format stream "~S" (section-name section))))

(defun ref-list-p (obj)
  (and (listp obj) (= (length obj) 2)))

(defun check-section-entries (entries section-name)
  "- __ENTRIES__ consists of docstrings, references and dynamically
  generated \"splices\" thereof in any order.

      - Docstrings are arbitrary strings in Markdown format.

      - References are [XREF][class]s given in the form `(NAME LOCATIVE)`.
        For example, `(FOO FUNCTION)` refers to the function `FOO`, `(@BAR
        SECTION)` says that `@BAR` is a subsection of this
        one. `(BAZ (METHOD (T T T)))` refers to the default method of the
        three argument generic function `BAZ`. `(FOO FUNCTION)` is
        equivalent to `(FOO (FUNCTION))`. See the DRef DREF::@INTRODUCTION
        for more.

          The same name may occur in multiple references, typically with
          different DREF::@LOCATIVEs, but this is not required.

          The references are not LOCATEd until documentation is generated,
          so they may refer to things yet to be defined.

      - Splices consist of two elements: the :SPLICE keyword followed by a
        form that evaluates to a list of docstrings and references as
        described above. The returned list is spliced in the spirit of
        `,@` into the ENTRIES list. The spliced form is evaluated every
        time SECTION-ENTRIES is accessed (e.g. when
        @GENERATING-DOCUMENTATION) Example:

              :splice (list (if (find-package \"ABC\")
                                (read-from-string \"(abc:foo function)\")
                                \"ABC is not loaded.\"))"
  (loop while entries
        do (let ((entry (pop entries)))
             (if (eq entry :splice)
                 (pop entries)
                 (unless (or (stringp entry) (ref-list-p entry))
                   (malformed-ref-list-in-section-error "entry"
                                                        entry section-name))))))

(defun check-link-title-to (link-title-to section-name)
  (unless (or (null link-title-to)
              (ref-list-p link-title-to))
    (malformed-ref-list-in-section-error :link-title-to link-title-to
                                         section-name)))

(defun malformed-ref-list-in-section-error (what ref-list section-name)
  (error "~@<Malformed ~A ~S in ~S ~A. ~
         It should be of form (NAME LOCATIVE).~:@>"
         what (prin1-to-string/fully-qualified ref-list)
         'section (prin1-to-string/fully-qualified section-name)))

(defun prin1-to-string/fully-qualified (object)
  (let ((*package* (find-package :keyword)))
    (prin1-to-string object)))

(defun check-concept-keys (keys type name)
  (unless (and (listp keys) (every #'index-key-p keys))
    (error "~@<Malformed ~S ~S in ~S ~A. It should be a list of ~S~:@>"
           :keys keys type (prin1-to-string/fully-qualified name)
           '@concept-key)))

(defun index-key-p (object)
  (or (symbolp object)
      (index-subkey-p object)
      (and (listp object)
           (every #'index-subkey-p object))))

(defun index-subkey-p (object)
  (or (stringp object)
      (and (consp object)
           (stringp (car object))
           (stringp (cdr object)))))


;;;; Exporting

(defun export-some-symbols (section-name entries package)
  "- If __EXPORT__, NAME and the @NAMEs of references
  among ENTRIES which are SYMBOLs are candidates for exporting.

      [exportablep function][docstring]

      See DEFINE-PACKAGE if you use the export feature. The idea with
      conflating documentation and exporting is to force documentation of
      all exported symbols and to reduce duplication.

      > /NOTE Names in references from splices are not exported, as
      > they may change."
  (let ((package1 (find-package package)))
    (unless package1
      (error "~@<~S for ~S: Cannot export from non-existent package ~S.~:@>"
             'defsection section-name package))
    (when (exportablep section-name package1 section-name 'section)
      (export section-name package1))
    (loop while entries
          do (let ((entry (pop entries)))
               (cond ((eq entry :splice)
                      (pop entries))
                     ((listp entry)
                      (destructuring-bind (name locative) entry
                        (when (and (symbolp name)
                                   (exportablep section-name package1
                                                name locative))
                          (export name package1)))))))))

(defvar *on-exporting-non-accessible* nil)

(defun exportablep (section-name package symbol locative)
  "A candidate symbol is exported if

  - it is [accessible][find-symbol] in PACKAGE, and

  - there is a reference to it in the section being defined which is
    approved by EXPORTABLE-REFERENCE-P."
  (let* ((locative (if (listp locative) locative (list locative)))
         (exportablep (exportable-reference-p package symbol (first locative)
                                              (rest locative))))
    (when exportablep
      (if (symbol-accessible-in-package-p symbol package)
          t
          (when (eq *on-exporting-non-accessible* :warn)
            (warn "~@<~S for ~S: Cannot export non-accessible ~
                  symbol ~S from ~S.~:@>"
                  'defsection section-name symbol package))))))

(defun symbol-accessible-in-package-p (symbol package)
  (multiple-value-bind (symbol1 foundp)
      (find-symbol (symbol-name symbol) package)
    (and foundp (eq symbol1 symbol))))

(defgeneric exportable-reference-p (package symbol locative-type locative-args)
  (:documentation "Return true if SYMBOL is to be exported from
  PACKAGE when it occurs in a DEFSECTION in a reference with
  LOCATIVE-TYPE and LOCATIVE-ARGS. SYMBOL is [accessible][clhs] in
  PACKAGE.

  The default method calls EXPORTABLE-LOCATIVE-TYPE-P with
  LOCATIVE-TYPE and ignores the other arguments.

  By default, SECTIONs, GLOSSARY-TERMs, CONCEPTs and NOTEs are not
  exported although they are EXPORTABLE-LOCATIVE-TYPE-P. To export
  symbols naming sections from MGL-PAX, the following method could be
  added:

  ```
  (defmethod exportable-reference-p ((package (eql (find-package 'mgl-pax)))
                                     symbol (locative-type (eql 'section))
                                     locative-args)
    t)
  ```")
  (:method (package symbol locative-type locative-args)
    (declare (ignore package symbol locative-args))
    (exportable-locative-type-p locative-type)))

(defmethod exportable-reference-p
    (package symbol (locative-type (eql 'section)) locative-args)
  (declare (ignore package symbol locative-args))
  nil)

(defmethod exportable-reference-p
    (package symbol (locative-type (eql 'glossary-term)) locative-args)
  (declare (ignore package symbol locative-args))
  nil)

(defmethod exportable-reference-p
    (package symbol (locative-type (eql 'concept)) locative-args)
  (declare (ignore package symbol locative-args))
  nil)

(defmethod exportable-reference-p
    (package symbol (locative-type (eql 'note)) locative-args)
  (declare (ignore package symbol locative-args))
  nil)

(defgeneric exportable-locative-type-p (locative-type)
  (:documentation "Return true if symbols in references with
  LOCATIVE-TYPE are to be exported by default when they occur in a
  DEFSECTION. The default method returns T, while the methods for
  locative types [PACKAGE][locative], [METHOD][locative],
  [ASDF:SYSTEM][locative], and [INCLUDE][locative] return NIL.

  This function is called by the default method of
  EXPORTABLE-REFERENCE-P to decide what symbols DEFSECTION shall
  export when its EXPORT argument is true.")
  (:method (locative-type)
    (declare (ignore locative-type))
    t))

;;;; These methods must be defined here else the DEFSECTION forms in
;;;; pax.lisp will export too much.

(defmethod exportable-locative-type-p ((locative-type (eql 'package)))
  nil)

(defmethod exportable-locative-type-p ((locative-type (eql 'method)))
  nil)

(defmethod exportable-locative-type-p ((locative-type (eql 'asdf:system)))
  nil)

(defmethod exportable-locative-type-p ((locative-type (eql 'include)))
  nil)


(defclass glossary-term ()
  ((name
    :initarg :name :reader glossary-term-name
    :documentation "The name of the global variable whose value is
    this GLOSSARY-TERM object.")
   (title
    :initarg :title :reader glossary-term-title
    :documentation "A @TITLE or NIL. Used in generated
    documentation (see @MARKDOWN-OUTPUT) and is returned by DOCTITLE
    for GLOSSARY-TERM objects and GLOSSARY-TERM DREF::@DEFINITIONS.")
   (concepts :initform () :initarg :concepts :reader concept-keys*)
   (url
    :initarg :url :reader glossary-term-url
    :documentation "A string or NIL.")
   (docstring :initarg :docstring :reader glossary-term-docstring))
  (:documentation "See DEFINE-GLOSSARY-TERM."))

(defmacro define-glossary-term
    (name (&key title url (discard-documentation-p *discard-documentation-p*)
           concepts)
     &body docstring)
  "Define a global variable with NAME, and set it to a GLOSSARY-TERM
  object. TITLE, URL and DOCSTRING are Markdown strings or NIL.
  Glossary terms can be referred to with the GLOSSARY-TERM locative
  and are DOCUMENTed in the lightweight bullet + locative + name/title
  style. See the glossary entry @NAME for an example.

  - When a glossary term is linked to in documentation, its TITLE will
    be the link text instead of the name of the symbol (as with
    SECTIONs).

  - Glossary terms with non-NIL URLs are like external links: they are
    linked to their URL in the generated documentation. These offer a
    more reliable alternative to using Markdown reference links and
    are usually not included in SECTIONs.

  - If DISCARD-DOCUMENTATION-P, DOCSTRING will not be recorded to save
    memory.

  - CONCEPTS is a list of concept names and @CONCEPT-KEYs, for which
    this term is a _primary source_. See @INDEXING-CONCEPTS.

  By [default][*document-indices*], glossary terms are indexed
  alongside concepts."
  (check-concept-keys concepts 'glossary-term name)
  `(defparameter ,name
     (make-instance 'glossary-term
                    :name ',name :title ,title :url ,url :concepts ',concepts
                    :docstring ,(unless discard-documentation-p
                                  (apply #'concatenate 'string docstring)))))


(defclass concept ()
  ((name
    :initarg :name :reader concept-name
    :documentation "The name of the global variable whose value is
    this CONCEPT object.")
   (title :initarg :title :reader doctitle*)
   (keys :initarg :keys :reader multiplexing-concept-keys*))
  (:documentation
   "An OBJECT defined with DEFINE-CONCEPT. See also the CONCEPT locative
   type."))

(defmacro define-concept (name (&key title keys))
  "Define a CONCEPT for @INDEXING-CONCEPTS. TITLE is a STRING or NIL,
  while KEYS is a list of @CONCEPT-KEYs and SYMBOLs (naming other
  concepts, see below). See also the CONCEPT locative.

  When @GENERATING-DOCUMENTATION, if a [link][@linking] would be made
  to a CONCEPT, then:

  - The concept's :KEYS are recorded as @REFERENTs with the definition
    being documented as the @REFERRER.

      SYMBOLs in :KEYS are resolved to the concepts they name, and
      they are substituted with their keys recursively (circularities
      are not allowed, but there are no checks for them).

  - In the docstring being processed, the text denoting the name of
    the concept is replaced by the concept's :TITLE or the empty
    string if the title is NIL. In an ambiguous @UNSPECIFIC-LINK, the
    links to concepts are simply removed.

  By convention, names of TITLEd concepts start with a #\\@ character,
  to indicate that these names are part of the sentence flow, as their
  titles are substituted for their mentions. Names of unTITLEd
  concepts start with a #\\~ character to indicate that they are pure
  index key multiplexers, and do not appear in the generated
  documentation.

  See also DEFINE-GLOSSARY-TERM."
  (check-concept-keys keys 'concept name)
  `(defparameter ,name
     (make-instance 'concept :name ',name :title ,title :keys ',keys)))


(defmacro define-package (package-name &body options)
  "This is like CL:DEFPACKAGE but portably additive.
  Use this if you use DEFSECTION to export stuff.

  Additive means that OPTIONS (e.g. `(:USE \"MYPKG\")`) are translated
  to `(USE-PACKAGE \"MYPKG\")` and executed in the order given by
  [DEFPACKAGE][clhs]:

  1. :SHADOW and :SHADOWING-IMPORT-FROM
  2. :USE
  3. :IMPORT-FROM and :INTERN
  4. :EXPORT

  The non-standard option :LOCAL-NICKNAMES is handled after these.
  Then come SBCL's :IMPLEMENT and :LOCK options.

  Notable consequences of the above:

  - No warnings and errors are signalled when the redefined package is
    at variance with the current state of the package. For example,
    package variance occurs when symbols are exported by calling
    EXPORT (as is the case with DEFSECTION) as opposed to adding
    :EXPORT forms to the DEFPACKAGE form and the package definition is
    subsequently reevaluated. See the section on [package
    variance](http://www.sbcl.org/manual/#Package-Variance) in the
    SBCL manual.

  - DEFPACKAGE has an implementation-defined default for :USE.
    DEFINE-PACKAGE defaults to an empty :USE.

  - :NICKNAMES and :LOCAL-NICKNAMES are also additive.

  - If :DOCUMENTATION is not specified, it is not changed. To remove
    the documentation, use `(:DOCUMENTATION NIL)`.

  See UIOP:DEFINE-PACKAGE for an alternative that's not additive, but
  establishes the given definition removing e.g. nicknames, uses, and
  unexporting if necessary."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (ensure-package ',package-name ',options #+sbcl (sb-c:source-location))))

(defun ensure-package (package-name options &optional source-location)
  #-sbcl
  (declare (ignore source-location))
  (check-defpackage-options options)
  (let* ((nicknames (package-options :nicknames options :append))
         (shadows (package-options :shadow options :append))
         (shadowing-imports (package-options :shadowing-import-from options
                                             :collect))
         (use (package-options :use options :append))
         (imports (package-options :import-from options :collect))
         (interns (package-options :intern options :append))
         (exports (package-options :export options :append))
         (documentation (package-options :documentation options :single))
         (size (package-options :size options :single))
         ;; Extensions
         (local-nicknames (package-options :local-nicknames options :append))
         #+sbcl
         (implement (package-options :implement options :append))
         #+sbcl
         (lock (package-options :lock options :single))
         (pkg (ensure-package-names (string package-name)
                                    (mapcar #'string nicknames))))
    (declare (ignore size))
    (shadow (mapcar #'string shadows) pkg)
    (loop for (from . syms) in shadowing-imports
          do (shadowing-import (find-symbols-or-error (mapcar #'string syms)
                                                      (string from))
                               pkg))
    (use-package (mapcar #'string use) pkg)
    (loop for (from . syms) in imports
          do (import (find-symbols-or-error (mapcar #'string syms)
                                            (string from))
                     pkg))
    (dolist (intern interns)
      (intern (string intern) pkg))
    ;; On CCL and CLISP, (EXPORT ()) turns into (EXPORT (NIL))
    ;; https://github.com/Clozure/ccl/issues/228.
    (when exports
      (export (mapcar (lambda (s) (intern (string s) pkg))
                      exports)
              pkg))
    (loop for (local-nickname actual-package) in local-nicknames
          do ;; Changing a local nickname's actual package is a
             ;; continuable error, as is adding a local nickname for
             ;; "CL". So, just remove LOCAL-NICKNAME before adding it.
             (remove-package-local-nickname local-nickname pkg)
             (add-package-local-nickname local-nickname actual-package pkg))
    #+sbcl
    (unless (eq lock :unspecified)
      (if lock
          (sb-ext:lock-package pkg)
          (sb-ext:unlock-package pkg)))
    #+sbcl
    (sb-ext:add-implementation-package implement pkg)
    (unless (eq documentation :unspecified)
      (setf (documentation pkg t) documentation))
    ;; The rest of the implementations don't seem to record source
    ;; locations of packages. See e.g. DREF-TEST::WORKING-LOCATIVE-P.
    #+sbcl
    (when source-location
      (setf (sb-impl::package-source-location pkg) source-location))
    #+ccl
    (ccl:record-source-file (package-name pkg) 'package)
    pkg))

(defun check-defpackage-options (options)
  (loop for option in options
        unless (and (listp option)
                    (member (first option)
                            '(:nicknames :shadow :shadowing-import-from
                              :use :import-from :intern :export
                              :documentation :size :local-nicknames
                              #+sbcl :lock #+sbcl :implement)))
          do (error "~@<Unexpected option ~S in ~S.~:@>"
                    option 'define-package)))

(defun package-options (name options mode)
  (ecase mode
    (:append (loop for (opt . args) in options
                   when (eq opt name)
                     append args))
    (:collect (loop for (opt . args) in options
                    when (eq opt name)
                      collect args))
    (:single (let ((matches (loop for option in options
                                  when (eq (first option) name)
                                    do (unless (= (length (rest option)) 1)
                                         (error "Malformed option ~S." option))
                                    and collect (second option))))
               (when (rest matches)
                 (error "The ~S option can only occur once." name))
               (if (endp matches)
                   :unspecified
                   (first matches))))))

;;; Ensure that package NAME (a string) exists with NICKNAMES (a list
;;; of strings).
(defun ensure-package-names (name nicknames)
  ;; This mimics the behaviour of DEFPACKAGE.
  (let ((actual-package (cdr (assoc name (package-local-nicknames *package*)
                                    :test #'string=))))
    (when actual-package
      (error "~@<~S is a package-local nickname for ~A in ~S.~:@>"
             name actual-package *package*)))
  (if (find-package name)
      (let ((old-name (package-name (find-package name))))
        ;; If NAME is a nickname of a package, then this renames that
        ;; package to NAME, removes NAME from its nicknames but adds
        ;; the old package name instead.
        (rename-package name name
                        (remove name
                                (union (package-nicknames name)
                                       (cons old-name nicknames)
                                       :test #'string=)
                                :test #'string=)))
      (make-package name :nicknames nicknames :use ())))

(defun find-symbols-or-error (symbol-names package-name)
  (let ((package (uiop:find-package* package-name)))
    (mapcar (lambda (name)
              (uiop:find-symbol* name package))
            symbol-names)))


;;; Arrange for the home package of these LOCATIVEs (exported by DRef)
;;; to be PAX. The home packages are visible in links, and from that
;;; point of view, DRef is an implementation detail.
(export 'locative)
(export 'docstring)
(export 'constant)
(export 'macro)
(export 'symbol-macro)
(export 'accessor)
(export 'reader)
(export 'writer)
(export 'structure-accessor)
(export 'include)
(export 'unknown)
