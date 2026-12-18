(in-package :mgl-pax)

(in-readtable pythonic-string-syntax)

(defsection @generating-documentation (:title "Generating Documentation")
  (@document-function section)
  (@browsing-live-documentation section)
  (@markdown-support section)
  (@codification section)
  (@linking section)
  (@local-definition section)
  (@overview-of-escaping section)
  (@indexing section)
  (@output-formats section)
  (@document-implementation-notes section)
  (@documentation-utilities section))

;;; This is the core of the DOCUMENT function, presented here for an
;;; overview.
;;;
;;; Markdown is generated in 2.5 passes. In the 1st pass, the output
;;; is discarded, but we
;;;
;;; - COLLECT-HEADINGs,
;;; - populate PAGE-DEFINITIONS,
;;; - set PAGE-WRITTEN-IN-FIRST-PASS-Ps.
;;;
;;; In the 2nd pass, output goes to the real output stream(s) (see
;;; PAGE-TEMP-STREAM-SPEC), and with the information gathered in the
;;; first pass, we may
;;;
;;; - PRINT-TOPLEVEL-SECTION-LIST for each PAGE-WRITTEN-IN-FIRST-PASS-P,
;;; - PRINT-TABLE-OF-CONTENTS for top-level sections,
;;; - add prev/next/up links to sections (FANCY-NAVIGATION),
;;; - know what definitions are @LINKABLE.
;;;
;;; In the 2.5th pass, we add Markdown reference link definitions,
;;; headers, footers, and convert Markdown to another format if
;;; necessary.
(defmacro %document (documentable stream page-specs)
  (once-only (documentable stream page-specs)
    `(with-documentable-bindings (documentable)
       (with-target-maps ()
         (let ((*local-definitions* ())
               (*pages* (page-specs-to-pages ,documentable ,stream
                                             ,page-specs)))
           (with-headings ()
             ;; 1st pass
             (let ((*first-pass* t)
                   (*page* (last-elt *pages*)))
               (document-documentable ,documentable (make-broadcast-stream)))
             (finalize-pages *pages*)
             ;; 2nd pass
             (let ((*first-pass* nil))
               (print-toplevel-section-lists *pages*)
               ;; Initially, send output to the default page (built
               ;; for STREAM). Note that on PAGE-BOUNDARIES,
               ;; DOCUMENT-OBJECT (method (dref t)) redirects the
               ;; output.
               (with-temp-output-to-page (,stream (last-elt *pages*))
                 (document-documentable ,documentable ,stream))
               ;; 2.5th pass
               (mapcar #'finalize-page-output *pages*))))))))

(defvar *first-pass*)


;;;; Numbering and collecting headings

(defmacro with-headings (() &body body)
  `(let ((*headings* (make-array 128 :adjustable t :fill-pointer 0))
         (*heading-number* ())
         (*heading-level* 0))
     ,@body))

;;; The section number of the most recent WITH-HEADING. It is a
;;; mutable list of integers, whose length is the nesting depth. The
;;; number of top-level headings is '(), but they append a 0 to the
;;; end of *HEADING-NUMBER* for the processing of headings nested in
;;; them (or a NIL for unnumbered headings). When such a nested
;;; WITH-HEADING is encountered, the last number is INCFed, and that
;;; will be its heading numbers (i.e. (1) here). Then another 0 is
;;; added to the end of *HEADING-NUMBER* for the BODY of WITH-HEADING,
;;; and processing goes on.
(defvar *heading-number* ())

;;; (LENGTH *HEADING-NUMBER*)
(defvar *heading-level* 0)

;;; This is a vector of HEADING objects in the order of generation
;;; during the second pass.
(defvar *headings*)

(defun numbered-heading-number-p (heading-number)
  (not (member nil heading-number)))

#+sbcl
(declaim (sb-ext:freeze-type heading))
(defstruct heading
  object
  title
  number
  level)

(defun collect-heading (object title)
  (vector-push-extend (make-heading :object object :title title
                                    :number (copy-list *heading-number*)
                                    :level *heading-level*)
                      *headings*))

;;; PAX-APROPOS* binds this to :DETAILED or :TERSE.
(defvar *document-list-view* nil)

(defun document-definition-title-or-anchor (dref &key (format :markdown))
  (or (document-definition-title dref :format format)
      (ecase format
        ((:markdown)
         (escape-markdown (dref-to-anchor dref)))
        ((nil)
         (list (dref-to-anchor dref))))))

;;; This is the implementation of the WITH-HEADING macro.
(defun/auto call-with-heading (stream dref link-title-to numbered fn)
  (assert (= *heading-level* (length *heading-number*)))
  (let ((level *heading-level*)
        (numbered (and numbered (numbered-heading-number-p *heading-number*)))
        (title-pt (document-definition-title-or-anchor dref :format nil)))
    (when (and numbered (plusp level))
      (let ((last (last *heading-number*)))
        (when (first last)
          (incf (first last)))))
    (when *first-pass*
      (collect-heading dref title-pt))
    (cond (*document-list-view*
           (documenting-definition (stream :arglist (ensure-list
                                                     (doctitle dref)))))
          (t
           (unless *first-pass*
             (print-section-title stream dref
                                  (if numbered
                                      (cons (format-heading-number) title-pt)
                                      title-pt)
                                  link-title-to)
             (print-table-of-contents dref stream))
           (let ((*heading-number* (append *heading-number*
                                           (list (if numbered 0 nil))))
                 (*heading-level* (1+ *heading-level*)))
             (funcall fn stream))))))

;;; Add this many #\# to Markdown section headings in the output. This
;;; is for when a section that is a subsection of another is
;;; documented on its own page by DOCUMENT/LIVE.
(defvar *heading-offset* 0)

(defmacro with-heading-offset ((object) &body body)
  `(let ((*heading-offset* (heading-offset ,object)))
     ,@body))

;;; Determine what SECTION's *HEADING-LEVEL* would be under its root
;;; ancestor.
(defun heading-offset (object)
  ;; This calculation is quite expensive. Don't do it if it's not
  ;; going to be used.
  (unless *document-list-view*
    (multiple-value-bind (foundp depth) (and (not (stringp object))
                                             (find-root-section object))
      (if foundp
          depth
          ;; OBJECT is not a SECTION (or a reference to one), neither is
          ;; it contained in a SECTION. Start from H2. This only affects
          ;; ASDF:SYSTEMs in stock PAX.
          1))))


;;; A PAGE is basically a single Markdown or HTML file to where the
;;; documentation of some definitions is written. Constructed by
;;; PAGE-SPECS-TO-PAGES.
#+sbcl
(declaim (sb-ext:freeze-type page))
(defstruct page
  ;; A list of DREFs and STRINGs, populated by
  ;; PAGE-SPEC-OBJECTS-TO-BOUNDARIES in the first pass. In the second
  ;; pass, output is redirected to this page, when encountering one of
  ;; these definitions.
  boundaries
  ;; The second pass writes the Markdown output to this stream. It's
  ;; actually STREAM-SPEC (see WITH-OPEN-STREAM-SPEC) to allow the
  ;; temporary stream to
  ;;
  ;; - be created lazily so that no stray files are left around and
  ;;   only a small number of fds are needed even for a huge project;
  ;;
  ;; - be opened multiple times (which is not a given for string
  ;;   streams).
  temp-stream-spec
  ;; FINALIZE-PAGE-OUTPUT may convert the Markdown in TEMP-STREAM-SPEC
  ;; to a non-Markdown format or do final touchups.
  final-stream-spec
  ;; URI-FRAGMENT is a string such as "doc/manual.html" that specifies
  ;; where the page will be deployed on a webserver. It defines how
  ;; links between pages will look. If it's not specified, and OUTPUT
  ;; refers to a file, then it defaults to the name of the file. If
  ;; URI-FRAGMENT is NIL, then no links will be made to or from that
  ;; page.
  uri-fragment
  ;; See PAGE-SPECS-TO-PAGES for HEADER-FN, FOOTER-FN and
  ;; SOURCE-URI-FN.
  header-fn
  footer-fn
  source-uri-fn
  ;; The DREFs written to this page. Set in the first pass.
  definitions
  ;; Any output written to this page (including plain docstrings)?
  written-in-first-pass-p
  written-in-second-pass-p
  ;; TARGET ids are short hashes (as STRINGs), and they go into
  ;; Markdown reference links. Due to possible collisions, they are
  ;; context-dependent, so to keep TARGETs immutable, ids are in this
  ;; hash table.
  (target-to-id (make-hash-table :test #'eq))
  ;; A TARGET-ID to TARGET hash table for MD5 collision detection
  (id-to-target (make-hash-table :test #'equal))
  ;; The set of TARGETs linked to from this page. For
  ;; REFLINK-DEFINITIONS and LINK-TO-DEFINITION. Populated in the 2nd
  ;; pass. EQ is fine because we only use it with with TARGET-DREFs
  ;; and TARGETs are interned in *TARGETS*.
  (linked-to (make-hash-table :test #'eq) :type hash-table)
  ;; For numbering DYNAMIC-SECTION-DREFs.
  (next-dyn-id 0 :type integer)
  (id-to-dynamic-section (make-hash-table))
  (used-dynamic-anchors (make-hash-table :test #'equal)))

;;; All the PAGEs in a DOCUMENT call.
(defvar *pages*)

;;; The current page where output is being sent.
(defvar *page* nil)

(defvar *page-stream*)

(defmacro with-temp-output-to-page ((stream page) &body body)
  (once-only (page)
    (with-gensyms (stream-spec)
      `(flet ((foo (,stream)
                ,@body))
         (if (or (null ,page) (eq ,page *page*))
             (foo *page-stream*)
             (let ((,stream-spec (page-temp-stream-spec ,page)))
               (with-open-stream-spec (,stream ,stream-spec
                                       :direction :output)
                 (let ((*page* ,page)
                       (*page-stream* ,stream))
                   (foo ,stream)))))))))

(defmacro with-temp-input-from-page ((stream page) &body body)
  `(with-open-stream-spec (,stream (page-temp-stream-spec ,page))
     ,@body))

(defmacro with-final-output-to-page ((stream page) &body body)
  `(with-open-stream-spec (,stream (page-final-stream-spec ,page)
                           :direction :output)
     ;; This allows HEADER-FN and FOOTER-FN to support linking
     ;; references with LINK-TO-URI.
     (let ((*page* ,page))
       ,@body)))


;;; A link TARGET identifies a definition on a PAGE. Note that the
;;; same definition may be written to multiple pages (usually a bad
;;; idea).
#+sbcl
(declaim (sb-ext:freeze-type target))
(defstruct target
  (dref nil :type dref)
  ;; STRING pages denote URLs (see EXTERNAL-DREF-URLs). NULL pages are
  ;; to support "pax:" URLs for LIVEP.
  (page nil :type (or page string null)))

;;; An EQUAL hash table, mapping a DREF in (NAME . LOCATIVE) form to
;;; its TARGET within a single DOCUMENT call. FINALIZE-PAGES populates
;;; this after the first pass with all definitions that are being
;;; documented. In case the same definition is documented on multiple
;;; pages, links will target the last such page.
;;;
;;; FIND-TARGET may add more TARGETs in the second pass when LIVEP and
;;; for CLHS definitions.
(defvar *targets*)

(declaim (inline set-target))
(defun set-target (key target)
  (setf (gethash key *targets*) target))

(declaim (inline get-target))
(defun get-target (key)
  (gethash key *targets*))

(declaim (ftype function maybe-add-targets-for-live-definitions))

;;; Called at the end of the first pass. Reverse PAGE-DEFINITIONS (so
;;; that it's in depth-first order) and add a TARGET to *TARGETS* for
;;; all definitions on each page.
(defun finalize-pages (pages)
  (dolist (page pages)
    (setf (page-definitions page) (reverse (page-definitions page)))
    (dolist (dref (page-definitions page))
      (set-target (dref-ht-key dref) (make-target :dref dref :page page)))
    ;; Reset to 0 so that the second pass produces the same ids
    ;; (assuming some determinism in the dynamic generation).
    (setf (page-next-dyn-id page) 0))
  (maybe-add-targets-for-live-definitions))

(defun find-target (dref)
  (declare (type dref dref))
  (assert (not *first-pass*))
  (let ((key (dref-ht-key dref)))
    (or (get-target key)
        (when-let (url (external-dref-url dref))
          (set-target key (make-target :dref dref :page url)))
        (maybe-add-pax-target key dref)
        ;; Maybe fall back on the CLHS definition.
        (when-let (clhs-target (and *document-link-to-hyperspec*
                                    (clhs-target dref)))
          (set-target key clhs-target)))))

;;; Create a "pax:" TARGET (null TARGET-PAGE) if open-linking.
(defun maybe-add-pax-target (key dref)
  (when (or (livep)
            ;; Under the following conditions, we `fake' a PAX target,
            ;; so that it makes to TARGETS-TO-TREE for relevant processing.
            ;;
            ;; For @TITLEd definitions, to get the link replaced with
            ;; with their title.
            (doctitle dref)
            ;; For NOTEs, to get auto-included.
            (typep dref 'note-dref)
            ;; Finally, this is to allow indexing CONCEPTs (see
            ;; MAYBE-INDEX-LINK).
            (multiplexing-concept-keys dref))
    (set-target key (make-target :dref dref :page nil))))

(defun fake-pax-target-p (target)
  (and (not (livep))
       (null (target-page target))))

(defun clhs-target (dref)
  (let ((clhs-dref (clhs-dref (dref-name dref) (dref-locative dref))))
    (when clhs-dref
      (or (get-target (dref-ht-key clhs-dref))
          ;; Ensure that if two CLHS DREFs are XREF=, then they are
          ;; EQ, so they have the same id (see ENSURE-TARGET-ID).
          (set-target (dref-ht-key clhs-dref)
                      (make-target :dref clhs-dref
                                   :page (find-clhs-url clhs-dref)))))))


;;; Record that a link is made from *DREF-BEING-DOCUMENTED* on *PAGE*
;;; to TARGET and return the TARGET-ID for TARGET. TARGET must be
;;; @LINKABLE.
(defun link-to-target (target)
  (declare (type target target))
  (assert (not *first-pass*))
  (assert (not (typep (target-dref target) 'concept-dref)))
  (let ((page (target-page target)))
    (assert (linkable-page-p page))
    (setf (gethash target (page-linked-to *page*)) t)
    (ensure-target-id target)))

(defun maybe-index (target)
  (let ((target-dref (target-dref target))
        (source-dref *dref-being-documented*))
    (when (and source-dref
               ;; We currently do not index external definitions.
               (not (stringp (target-page target))))
      (maybe-index-link source-dref target-dref))))

(defun link-to-definition (dref)
  (link-to-target (find-target dref)))

(defun target-id (target)
  (gethash target (page-target-to-id *page*)))

(defun ensure-target-id (target)
  (let ((target-to-id (page-target-to-id *page*))
        (id-to-target (page-id-to-target *page*)))
    (or (gethash target target-to-id)
        (let ((id (hash-target-anchor (dref-to-anchor (target-dref target))
                                      #'find-target-by-id)))
          (setf (gethash id id-to-target) target)
          (setf (gethash target target-to-id) id)))))

(defun find-target-by-id (id)
  (gethash id (page-id-to-target *page*)))

(defun definition-page (dref)
  (when-let (target (find-target dref))
    (target-page target)))

(defmacro with-target-maps (() &body body)
  `(let ((*targets* (make-hash-table :test #'equal)))
     (locally ,@body)))


(defsection @documentable (:title "DOCUMENTABLE")
  "The DOCUMENTABLE argument of DOCUMENT may be a single object (e.g.
  `#'PRINT`), a DREF::@DEFINITION such as `(DREF 'PRINT 'FUNCTION)`, a
  string, or a nested list of these. More precisely, DOCUMENTABLE is
  one of the following:

  - _single definition designator_: A [DREF][class] or anything else
    that is LOCATEable. This includes non-DREF [XREF][class]s and
    first-class objects such as [FUNCTION][class]s. The generated
    documentation typically includes the definition's DOCSTRING. See
    @MARKDOWN-OUTPUT for more.

  - _docstring_: A string, in which case it is processed like a
    docstring in DEFSECTION. That is, with [docstring sanitization]
    [@markdown-in-docstrings], @CODIFICATION, and @LINKING.

  - _list of documentables_: A nested list of LOCATEable objects and
    docstrings. The objects in it are documented in depth-first order.
    The structure of the list is otherwise unimportant."
  (*document-tight* variable))

(defvar/auto *document-tight* nil
  "Normally, DOCUMENT calls ENSURE-MD-PARAGRAPH before and after
  documenting each [atomic][clhs] @DOCUMENTABLE. If *DOCUMENT-TIGHT*
  is true, then this doesn't happen for top-level string
  documentables.")

(defvar *objects-being-documented* ())

(defun about-to-write-to-page ()
  (assert (not *first-pass*))
  (if (page-written-in-second-pass-p *page*)
      (unless (and *document-tight*
                   (list-of-one-p *objects-being-documented*)
                   (stringp (first *objects-being-documented*)))
        (%ensure-md-paragraph *page-stream*))
      (setf (page-written-in-second-pass-p *page*) t)))

;;; Stuff a description of *OBJECTS-BEING-DOCUMENTED* into known
;;; conditions. Resignal the rest as SIMPLE-ERROR or SIMPLE-WARNING
;;; with the context in the message.
(defmacro with-document-context (&body body)
  `(handler-bind ((condition-context-mixin
                    (lambda (c)
                      (append-condition-context
                       c "~A" (print-document-context nil))))
                  ((and error (not condition-context-mixin))
                    (lambda (e)
                      (if (find-restart 'continue e)
                          (cerror "Continue." "~S:~%~A~A" (type-of e) e
                                  (print-document-context nil))
                          (error "~S:~%~A~A" (type-of e) e
                                 (print-document-context nil)))))
                  ((and warning (not condition-context-mixin))
                    (lambda (w)
                      (unless (search "While documenting" (princ-to-string w))
                        (warn "~S~%~A~A" (type-of w) w
                              (print-document-context nil))
                        (muffle-warning w)))))
     ,@body))

(defun print-document-context (destination)
  (let ((*package* (find-package :keyword))
        (context (loop for object in *objects-being-documented*
                       when (typep object 'dref)
                         collect (list (dref-name object)
                                       (dref-locative object)))))
    (if context
        (format destination "~%  [While documenting ~{~S~^~%   in ~}]~%"
                context)
        (format destination ""))))

(defun document-documentable (documentable stream)
  (with-document-context
    (map-documentable (lambda (object1)
                        (with-heading-offset (object1)
                          (document-object object1 stream)))
                      documentable)))

(defmacro with-documentable-bindings ((documentable) &body body)
  (assert (symbolp documentable))
  `(call-with-documentable-bindings ,documentable
                                    (lambda (,documentable)
                                      (declare (ignorable ,documentable))
                                      ,@body)))

;;; Call FN with each thing within DOCUMENTABLE (see @DOCUMENTABLE).
;;; Handle special PROGV forms, which allow controlling the dynamic
;;; environment around DOCUMENT-OBJECT calls. This is not part of
;;; DOCUMENT's contract.
(defun map-documentable (fn documentable)
  (if (not (listp documentable))
      (funcall fn documentable)
      (with-documentable-bindings (documentable)
        (dolist (element documentable)
          (if (atom element)
              (funcall fn element)
              (map-documentable fn element))))))

;;; If DOCUMENTABLE is a list with a PROGV form as its first element:
;;;
;;;   ((PROGV <symbols-form> <values-form>)
;;;    <reference> <string> ...)
;;;
;;; then establish dynamic variable bindings with PROGV, EVALuating
;;; SYMBOLS-FORM and VALUES-FORM, and call FN with the REST of the
;;; list.
;;;
;;; Else, just call FN with DOCUMENTABLE.
(defun call-with-documentable-bindings (documentable fn)
  (if (and (listp documentable)
           (listp (first documentable))
           (eq (caar documentable) 'progv))
      (destructuring-bind (symbols-form values-form) (rest (first documentable))
        (progv (eval symbols-form) (eval values-form)
          (funcall fn (rest documentable))))
      (funcall fn documentable)))


(defsection @document-function (:title "The DOCUMENT Function")
  (document function)
  (@documentable section)
  (@document-return section)
  (@pages section)
  (@package-and-readtable section))

(defmacro with-format ((format) &body body)
  (with-gensyms (fn)
    `(flet ((,fn ()
              ,@body))
       (call-with-format ,format #',fn))))

;;; NIL, :PLAIN (only possibly with *FORMAT* :MARKDOWN), or :W3M (only
;;; possibly with *FORMAT* :HTML or :MARKDOWN)
(defvar *subformat* nil)

(defun/auto document (documentable &key (stream t) pages (format :plain))
  """Write DOCUMENTABLE in FORMAT to STREAM diverting some output to PAGES.
  FORMAT is one of [:PLAIN][@plain-output],
  [:MARKDOWN][@markdown-output], [:HTML][@html-output],
  [:PDF][@pdf-output] or [NIL][@dummy-output]. STREAM may be a
  [STREAM][type] object, T or NIL as with [CL:FORMAT][].

  To look up the documentation of the DOCUMENT function itself:

      (document #'document)

  The same with fancy markup:

      (document #'document :format :markdown)

  To document a SECTION:

      (document pax::@pax-manual)

  To generate the documentation for separate libraries with automatic
  cross-links:

      (document (list pax::@pax-manual dref::@dref-manual) :format :markdown)

  See @DOCUMENTATION-UTILITIES for more.

  Definitions that do not define a first-class object are supported
  via [DRef][dref::@dref-manual]:

      (document (dref:dref 'foo 'type))

  There are quite a few special variables that affect how output is
  generated. See @CODIFICATION, @LINKING-TO-THE-HYPERSPEC,
  @LINKING-TO-SECTIONS, @LINK-FORMAT and @OUTPUT-FORMATS.

  For the details, see the following sections, starting with
  @DOCUMENTABLE. Also see @EXTENSION-API and DOCUMENT-OBJECT*."""
  ;; Autoloading mgl-pax/transcribe on demand would be enough for most
  ;; situations, but when documenting PAX itself, it would cause the
  ;; documentables to change from the 1st pass to the 2nd.
  (ensure-transcribe-loaded)
  (with-definitions-cached (:dtype '(not (or argument dislocated)))
    (with-sections-cache ()
      (with-format (format)
        (let* ((*print-right-margin* (or *print-right-margin* 80))
               (3bmd-grammar:*smart-quotes* nil)
               (3bmd-math:*math* t)
               (3bmd-code-blocks:*code-blocks* t)
               (3bmd-code-blocks:*code-blocks-default-colorize*
                 (and (not (eq *subformat* :w3m))
                      :common-lisp))
               (3bmd-code-blocks::*colorize-name-map*
                 (if (eq *subformat* :w3m)
                     (make-hash-table)
                     3bmd-code-blocks::*colorize-name-map*))
               (*dref-being-documented* nil)
               ;; Prevent leaking context into a nested DOCUMENT call.
               ;; See the transcript in TRANSLATE-DOCSTRING-LINKS,
               ;; which does (DOCUMENT #'DIV2).
               (*section* nil)
               (*top-level-section* nil)
               (*indexing-section* nil)
               (*indexing-definitions* nil)
               (*indexing-dref-to-referrers* nil)
               (*indexing-concept-key-to-referrers* nil)
               (*document-title-cache* (make-hash-table :test #'equal))
               (*documentingp* t))
          (declare (special *document-title-cache*))
          (progv/find-symbol (("*NORMALIZE-SBCL-DOCSTRINGS*" "SB-PCL") nil)
            (document-return stream (%document documentable stream
                                               pages))))))))

(defun call-with-format (format fn)
  (let ((*real-format* format))
    (case format
      (:plain
       ;; 3BMD's :PLAIN is very broken. Take matters into our hands, and
       ;; make :PLAIN equivalent to :MARKDOWN without all the bells and
       ;; whistles.
       (note /plain-format
         "/PLAIN-STRIP-MARKUP

         - No link anchors are emitted.

         - No [section numbering][*document-max-numbering-level*].

         - No [table of contents][*document-max-table-of-contents-level*]."
         (let ((*format* :markdown)
               (*subformat* :plain)
               (*document-mark-up-signatures* nil)
               (*document-max-numbering-level* 0)
               (*document-max-table-of-contents-level* 0)
               (*document-text-navigation* nil))
           (handler-bind ((unresolvable-reflink #'output-label))
             (funcall fn)))))
      (:pdf
       (let ((*format* format)
             (*subformat* nil)
             (*document-pandoc-pdf-metadata-block*
               (concatenate
                'string
                (if (plusp *document-max-numbering-level*)
                    (format nil "numbersections: true~%secnumdepth: ~A~%"
                            *document-max-numbering-level*)
                    (format nil "numbersections: false~%"))
                (if (plusp *document-max-table-of-contents-level*)
                    (format nil "toc: true~%toc-depth: ~A~%"
                            *document-max-table-of-contents-level*)
                    (format nil "toc: false~%"))
                *document-pandoc-pdf-metadata-block*))
             (*document-max-numbering-level* 0)
             (*document-max-table-of-contents-level* 0)
             (*document-text-navigation* nil)
             (*document-url-versions* '(1)))
         (funcall fn)))
      (:w3m
       (let ((*format* :html)
             (*subformat* :w3m)
             (*document-fancy-html-navigation* nil))
         (funcall fn)))
      ;; For testing only
      (:md-w3m
       (let ((*format* :markdown)
             (*subformat* :w3m)
             (*document-fancy-html-navigation* nil))
         (funcall fn)))
      (t
       (let ((*format* format)
             (*subformat* nil))
         (funcall fn))))))


(defsection @pages (:title "PAGES")
  """The PAGES argument of DOCUMENT is to create multi-page documents
  by routing some of the generated output to files, strings or
  streams. PAGES is a list of page specs. A page spec is a [property
  list][clhs] with keys :OBJECTS, :OUTPUT, :URI-FRAGMENT,
  :SOURCE-URI-FN, :HEADER-FN and :FOOTER-FN.

  PAGES may look something like this:

  ```
  `((;; The section about SECTIONs and everything below it ...
     :objects (, @sections)
     ;; ... is so boring that it's not worth the disk space, so
     ;; send it to a string.
     :output (nil)
     ;; Explicitly tell other pages not to link to these guys.
     :uri-fragment nil)
    ;; Send the @EXTENSION-API section and everything reachable
    ;; from it ...
    (:objects (, @extension-api)
     ;; ... to build/tmp/pax-extension-api.html.
     :output "build/tmp/pax-extension-api.html"
     ;; However, on the web server html files will be at this
     ;; location relative to some common root, so override the
     ;; default:
     :uri-fragment "doc/dev/pax-extension-api.html"
     ;; Set html page title, stylesheet, charset.
     :header-fn 'write-html-header
     ;; Just close the body.
     :footer-fn 'write-html-footer)
    ;; Catch references that were not reachable from the above. It
    ;; is important for this page spec to be last.
    (:objects (, @pax-manual)
     :output "build/tmp/manual.html"
     ;; Links from the extension api page to the manual page will
     ;; be to ../user/pax-manual#<anchor>, while links going in
     ;; the opposite direction will be to
     ;; ../dev/pax-extension-api.html#<anchor>.
     :uri-fragment "doc/user/pax-manual.html"
     :header-fn 'write-html-header
     :footer-fn 'write-html-footer))
  ```

  Documentation is initially sent to a default stream (the STREAM
  argument of DOCUMENT), but output is temporarily redirected to :OUTPUT
  for the duration of generating documentation for a docstring or
  DREF::@DEFINITION that matches :OBJECTS, shadowing any existing
  redirection. This nesting typically happens when a SECTION
  references another definition and they both have their own page
  specs.

  [page-spec-objects-to-boundaries function][docstring]

  - __:OUTPUT__ can be a number of things:

      - NIL: collect output into a string.

      - T: send output to *STANDARD-OUTPUT*.

      - a STREAM: send output to that stream.

      - a LIST: send output to a file. The file is opened by APPLYing
        CL:OPEN to the list. One extra keyword argument is
        :ENSURE-DIRECTORIES-EXIST. If it's true,
        ENSURE-DIRECTORIES-EXIST will be called on the pathname (the
        first element) before it's opened.

      Note that even if PAGES is specified, STREAM acts as a
      catch-all, absorbing the generated documentation for references
      not claimed by any pages.

  - __:HEADER-FN__, if not NIL, is a function of a single stream
    argument, which is called just before the first write to the page.
    Since :FORMAT :HTML only generates HTML fragments, this makes it
    possible to print arbitrary headers, typically setting the title,
    CSS stylesheet, or charset.

  - __:FOOTER-FN__ is similar to :HEADER-FN, but it's called after the
    last write to the page. For HTML, it typically just closes the
    body.

  - __:URI-FRAGMENT__ is a string such as `"doc/manual.html"` that
    specifies where the page will be deployed on a webserver. It
    defines how links between pages will look. If it's not specified
    and :OUTPUT refers to a file, then it defaults to the name of the
    file. If :URI-FRAGMENT is NIL, then no links will be made to or
    from that page.

  - __:SOURCE-URI-FN__ is a function of a single, [DREF][class]
    argument. If it returns a value other than NIL, then it must be a
    string representing an \URI. This affects
    *DOCUMENT-MARK-UP-SIGNATURES* and
    *DOCUMENT-FANCY-HTML-NAVIGATION*. Also see MAKE-GIT-SOURCE-URI-FN.""")

;;; Convert the PAGES argument of DOCUMENT to PAGE objects.
(defun page-specs-to-pages (documentable stream page-specs)
  (mapcar #'page-spec-to-page
          (ensure-default-page-spec page-specs documentable stream)))

(defun ensure-default-page-spec (page-specs documentable stream)
  (let ((default (find :default page-specs :key #'page-spec-objects)))
    (cond (default
           (let ((others (remove default page-specs))
                 (default (copy-list default)))
             (setf (getf default :objects) documentable)
             (setf (getf default :output) (list stream))
             (append others `(,default))))
          (t
           (append page-specs `((:objects ,documentable
                                 :output (,stream))))))))

(defun page-spec-objects (page-spec)
  (getf page-spec :objects))

(defun page-spec-to-page (page)
  (destructuring-bind (&key objects output header-fn footer-fn
                       (uri-fragment nil uri-fragment-p)
                       source-uri-fn)
      page
    (let ((stream-spec (make-stream-spec-from-page-spec-output output)))
      (make-page
       :boundaries (page-spec-objects-to-boundaries objects)
       :temp-stream-spec (make-instance 'string-stream-spec)
       :final-stream-spec stream-spec
       :uri-fragment (or uri-fragment
                         (if (and (not uri-fragment-p)
                                  (typep stream-spec 'file-stream-spec))
                             (file-stream-spec-pathname stream-spec)
                             nil))
       :header-fn header-fn
       :footer-fn footer-fn
       :source-uri-fn (if (and (listp source-uri-fn)
                               (eq (first source-uri-fn) :maker))
                          ;; The maker returned by
                          ;; MAKE-GIT-SOURCE-URI-FN is slow as it
                          ;; invokes git. Don't call it if the
                          ;; PAGE-SOURCE-URI-FN won't be used.
                          (when (or (mark-up-signatures-with-links-p)
                                    (fancy-navigation-p))
                            (funcall (second source-uri-fn)))
                          source-uri-fn)))))

(defun make-stream-spec-from-page-spec-output (output)
  (destructuring-bind (spec &rest args) (if (and output (listp output))
                                            output
                                            (list output))
    (apply #'make-stream-spec spec
           (if (and (or (stringp spec) (pathnamep spec))
                    (eq *format* :pdf))
               (append args '(:element-type (unsigned-byte 8)))
               args))))

(defun page-spec-objects-to-boundaries (objects)
  "- __:OBJECTS__ is a list of objects whose definitions are LOCATEable.
  In addition, docstrings can be included. The latter can be useful if
  @DOCUMENTABLE includes a docstring.

      [boundary-page function][docstring]"
  (loop for object in (ensure-list objects)
        for maybe-located = (if (stringp object)
                                object
                                (locate object nil))
        when maybe-located
          collect maybe-located))

;;; Return the first page whose PAGE-BOUNDARIES have DREF.
(defun boundary-page (dref-or-string)
  "- A docstring matches :OBJECTS if it is EQ to one of its elements.

  - A DREF::@DEFINITION matches :OBJECTS if it is XREF= to one of its
    [DREF][class] elements.

  If multiple page specs match, then the first one has precedence."
  (etypecase dref-or-string
    (string
     (dolist (page *pages*)
       (when (find dref-or-string (page-boundaries page))
         (return page))))
    (dref
     (dolist (page *pages*)
       (dolist (boundary (page-boundaries page))
         (when (and (typep boundary 'dref)
                    ;; Like XREF=, but with DREF-DOCUMENT-LOCATIVE
                    (equal (dref-name boundary) (dref-name dref-or-string))
                    (equal (dref-document-locative boundary)
                           (dref-document-locative dref-or-string)))
           (return-from boundary-page page)))))))


(defsection @package-and-readtable (:title "Package and Readtable")
  "While generating documentation, symbols may be read from docstrings
  and printed. Our goal in general is to use the *PACKAGE* and
  *READTABLE* in effect at the time the docstring was READ. This keeps
  the correspondence between

  - @M-. and @LINKING, and
  - interned symbols and @CODIFICATION.

  What values of *PACKAGE* and *READTABLE* are used is determined
  separately for each definition being documented. For a SECTION, its
  SECTION-PACKAGE and SECTION-READTABLE are in effect.

  For non-SECTION definitions, the package and the readtable are given
  by the following rules. If multiple rules provide a non-NIL package,
  then the first such rule takes precedence and similarly for the
  readtable.

  - `\\DOCSTRING`: The second value returned by DOCSTRING for the
    definition provides the package.

      - If the value of *PACKAGE* in effect at the time of definition
        was captured (e.g. by DEFINE-LOCATIVE-TYPE), then DOCSTRING
        returns that.

      - The user may provide defaults for the package. See
        DREF-EXT:DOCSTRING* (especially the _package-wide default_).

  - _Home section_: If the definition has a HOME-SECTION, then the
    home section's SECTION-PACKAGE and SECTION-READTABLE are used.

  - _Arglist heuristic_: If the definition has an argument list, then
    the package of the first argument that's not external in any
    package is used.

  - _Name heuristic_: If the definition is DREF::@NAMEd by a symbol,
    then its SYMBOL-PACKAGE is used, and *READTABLE* is set to the
    standard readtable `(NAMED-READTABLES:FIND-READTABLE
    :COMMON-LISP)`.

  - _Default_: *PACKAGE* is set to the `CL-USER` package and
    *READTABLE* to the standard readtable.

  The values thus determined come into effect after the name itself is
  printed, for printing of the arglist and the docstring.

      CL-USER> (pax:document #'foo)
      - [function] FOO <!> X Y &KEY (ERRORP T)

          Do something with X and Y.

  In the above, the `<!>` marks the place where *PACKAGE* and
  *READTABLE* are bound."
  (home-section function)
  (*document-normalize-packages* variable))

(defun/auto home-section (object)
  """The home section of an object is a SECTION that contains the
  object's definition in its SECTION-ENTRIES or NIL. In the
  overwhelming majority of cases there should be at most one
  containing section.

  If there are multiple containing sections, the following apply.

  - If the DREF::@NAME of the definition is a non-keyword symbol, only
    those containing sections are considered whose package is closest
    to the SYMBOL-PACKAGE of the name, where closest is defined as
    having the longest common prefix between the two PACKAGE-NAMEs.

  - If there are multiple sections with equally long matches or the
    name is not a non-keyword symbol, then it's undefined which one is
    the home section.

  For example, `(MGL-PAX:DOCUMENT FUNCTION)` is an entry in the
  `\MGL-PAX::@BASICS` section. Unless another section that contains it
  is defined in the `MGL-PAX` package, the home section is guaranteed
  to be `\MGL-PAX::@BASICS` because the SYMBOL-PACKAGEs of
  MGL-PAX:DOCUMENT and `\MGL-PAX::@BASICS` are the same (hence their
  common prefix is maximally long).

  This scheme would also work, for example, if the [home package][clhs]
  of DOCUMENT were `MGL-PAX/IMPL`, and it were reexported from
  `MGL-PAX` because the only way to externally change the home package
  would be to define a containing section in a package like
  `MGL-PAX/IMP`.

  Thus, relying on the package system makes it possible to find the
  intended home section of a definition among multiple containing
  sections with high probability. However, for names which are not
  symbols, there is no package system to take advantage of."""
  (with-sections-cache ()
    (first (find-parent-sections object))))

(defun guess-package-and-readtable (dref requested-package requested-readtable)
  (if (and requested-package requested-readtable)
      ;; Avoid the high cost of HOME-SECTION.
      (values requested-package requested-readtable)
      (let ((home-section (home-section dref)))
        (values (or requested-package
                    (and home-section (section-package home-section))
                    (multiple-value-call #'guess-package-from-arglist
                      (arglist dref))
                    (and (symbolp (dref-name dref))
                         (symbol-package (dref-name dref)))
                    (find-package :cl-user))
                (or requested-readtable
                    (and home-section (section-readtable home-section))
                    named-readtables::*standard-readtable*)))))

;;; Unexported argument names are highly informative about *PACKAGE*
;;; at read time. No one ever uses fully-qualified internal symbols
;;; from another package for arguments, right?
(defun guess-package-from-arglist (arglist &optional arglist-type)
  (let ((args (or (ignore-errors (arglist-parameters arglist arglist-type)))))
    (dolist (arg args)
      (when (and (symbolp arg)
                 (not (external-symbol-in-any-package-p arg)))
        (return (symbol-package arg))))))

(defmacro with-dref-doc-package-and-readtable ((dref) &body body)
  (alexandria:once-only (dref)
    `(multiple-value-bind (*package* *readtable*)
         (guess-package-and-readtable ,dref (nth-value 1 (docstring ,dref))
                                      *readtable*)
       ,@body)))

(defvar/auto *document-normalize-packages* t
  "Whether to print `[in package <package-name>]` in the documentation
  when the package changes.")


;;;; DOCUMENT-OBJECT

(defgeneric document-object (object stream)
  (:method :around (object stream)
    (declare (ignorable stream))
    (let ((*objects-being-documented* (cons object *objects-being-documented*)))
      (let ((docover (and (typep object 'xref)
                          (not (typep object 'docover-dref))
                          (dref (xref-name object)
                                `(docover ,(xref-locative object))
                                nil))))
        (cond (docover
               (document-object docover stream))
              ((typep object 'dref)
               (let ((*dref-being-documented* object))
                 (maybe-index-dref object)
                 (call-next-method)))
              (t
               (call-next-method))))))
  (:method (object stream)
    (document-object (locate object) stream))
  (:method ((string string) stream)
    (let ((page (boundary-page string)))
      (if *first-pass*
          (let ((*page* (or page *page*)))
            (setf (page-written-in-first-pass-p *page*) t))
          (with-temp-output-to-page (stream page)
            (about-to-write-to-page)
            (document-docstring string stream :indentation ""
                                :paragraphp nil)))))
  ;; LOCATE non-DREF XREFs.
  (:method ((xref xref) stream)
    (let ((warn-if-undefined
            (and (livep)
                 ;; It is an error for explicit arguments to DOCUMENT
                 ;; to have no definition even when open-linking (so
                 ;; that `mgl-pax-document' produces errors when it
                 ;; must), but we want to document what we can even if
                 ;; a section contains undefined stuff.
                 *section*)))
      (if warn-if-undefined
          (multiple-value-bind (dref error)
              (handler-case
                  (locate xref)
                (locate-error (e) (values nil e)))
            (if dref
                (document-object dref stream)
                (when *first-pass*
                  (warn "~@<Not documenting ~S: ~A~:@>" xref error))))
          (document-object (locate xref) stream))))
  (:method ((dref dref) stream)
    (handler-bind
        (((and warning (not title-parsing-failure))
           (lambda (warning)
             (when (and (sanitize-aggressively-p)
                        ;; KLUDGE
                        (not (search "Transcript" (princ-to-string warning))))
               (muffle-warning warning)))))
      (maybe-record-index-referent dref)
      (let ((page (boundary-page dref)))
        (if *first-pass*
            (let ((*page* (or page *page*)))
              (push dref (page-definitions *page*))
              (setf (page-written-in-first-pass-p *page*) t)
              (document-object* (or (resolve dref nil) dref) stream))
            (with-temp-output-to-page (stream page)
              (about-to-write-to-page)
              (document-object* (or (resolve dref nil) dref) stream)
              (%ensure-md-paragraph stream)))))))


(defun finalize-page-output (page)
  (when (and (page-written-in-first-pass-p page)
             ;; With @DUMMY-OUTPUT, discard anything that might be written.
             *format*)
    (let ((markdown-string
            (if (typep (page-temp-stream-spec page) 'string-stream-spec)
                (string-stream-spec-string (page-temp-stream-spec page))
                (with-temp-input-from-page (stream page)
                  (read-stream-content-into-string stream))))
          (reflink-definitions (reflink-definitions page)))
      (delete-stream-spec (page-temp-stream-spec page))
      (with-final-output-to-page (stream page)
        (when (page-header-fn page)
          (funcall (page-header-fn page) stream))
        ;; To see the raw WRITE-MARKDOWN-PT output.
        #+nil
        (write-string markdown-string stream)
        (reprint-in-format markdown-string reflink-definitions stream)
        (when (page-footer-fn page)
          (funcall (page-footer-fn page) stream))))
    (unmake-stream-spec (page-final-stream-spec page))))


;;; Return a list definitions for reference links that were linked to
;;; on the current page.
(defun reflink-definitions (page)
  (unless (eq *subformat* :plain)
    (let* ((*page* page)
           (targets (sort (hash-table-keys (page-linked-to *page*))
                          #'string< :key #'target-id))
           (*package* (find-package :keyword)))
      (loop for target in targets
            do (assert (not (target-p (target-page target))))
            collect `(:reference
                      :label (,(target-id target))
                      :source ,(if (stringp (target-page target))
                                   (target-page target)
                                   (target-uri target))
                      :title ,(reflink-definition-title target))))))

(defun reflink-definition-title (target)
  (let ((dref (target-dref target)))
    (or (document-definition-title dref)
        (dref-to-anchor dref))))

(declaim (ftype function prepare-parse-tree-for-printing-to-pandoc-pdf))
(declaim (ftype function print-pandoc-pdf))

;;; Process MARKDOWN-STRING block by block to limit maximum memory usage.
(defun reprint-in-format (markdown-string markdown-reflinks stream)
  (let ((markdown-pt (parse-mixed-markdown markdown-string))
        (reflinks-pt (if (listp markdown-reflinks)
                         markdown-reflinks
                         (parse-markdown markdown-reflinks))))
    (when reflinks-pt
      (close-open-paragraph markdown-pt))
    (if (eq *format* :pdf)
        (print-pandoc-pdf (append (prepare-parse-tree-for-printing-to-pandoc-pdf
                                   markdown-pt)
                                  reflinks-pt)
                          stream)
        (note /markdown-reflink-definitions
          "- When @BROWSING-LIVE-DOCUMENTATION, the page displayed can be of,
  say, a single function within what would constitute the offline
  documentation of a library. Because Markdown reference link
  definitions, for example

          [Daring Fireball]: http://daringfireball.net/

      can be defined anywhere, they wouldn't be resolvable in that
      case, so their use is discouraged. Currently, only reflink
      definitions within the documentation of the same
      DREF::@DEFINITION are guaranteed to be resolvable. This is left
      intentionally vague because the specifics are subject to change.

      See DEFINE-GLOSSARY-TERM for a better alternative to Markdown
      reference links."
          (multiple-value-bind (3bmd::*md-default-block-chars-to-escape*
                                3bmd::*md-default-inline-chars-to-escape*
                                3bmd::*extension-to-md-block-chars-to-escape*
                                3bmd::*extension-to-md-inline-chars-to-escape*)
              (if (eq *subformat* :plain)
                  ;; Turn off all escaping.
                  (values "" "" (make-hash-table) (make-hash-table))
                  (values 3bmd::*md-default-block-chars-to-escape*
                          3bmd::*md-default-inline-chars-to-escape*
                          3bmd::*extension-to-md-block-chars-to-escape*
                          3bmd::*extension-to-md-inline-chars-to-escape*))
            (print-markdown (append (prepare-parse-tree-for-printing
                                     markdown-pt)
                                    reflinks-pt)
                            stream :format *format*))))))

(defun reflink-defs (tree)
  (remove-if-not (lambda (tree)
                   (parse-tree-p tree :reference))
                 tree))

(defun prepare-parse-tree-for-printing (parse-tree)
  (cond ((eq *subformat* :w3m)
         (prepare-parse-tree-for-printing-to-w3m parse-tree))
        ((eq *subformat* :plain)
         (prepare-parse-tree-for-printing-to-plain parse-tree))
        (t parse-tree)))


(defsection @document-return (:title "Return Values")
  "If PAGES are NIL, then DOCUMENT /M-- like CL:FORMAT /M-- returns a
  string (when STREAM is NIL) else NIL.

  If PAGES, then a list of output designators are returned, one for
  each non-empty page (to which some output has been written), which
  are determined as follows.

  - The string itself if the output was to a string.

  - The stream if the output was to a stream.

  - The pathname of the file if the output was to a file.

  If the default page given by the STREAM argument of DOCUMENT was
  written to, then its output designator is the first element of the
  returned list. The rest of the designators correspond to the
  non-empty pages in the PAGES argument of DOCUMENT in that order.")

(defun document-return (stream outputs)
  (let ((default-page-output (last-elt outputs))
        (page-outputs (remove nil (butlast outputs))))
    (cond (page-outputs
           (if default-page-output
               (cons default-page-output page-outputs)
               page-outputs))
          ((null stream)
           default-page-output)
          (t
           nil))))


;;;; URIs of stuff

(defun object-uri (object)
  (when-let (dref (locate object))
    (when-let (target (find-target dref))
      (target-uri target))))

;;; With w3m, the URLs are like "pax:clhs", but with MGL-PAX/WEB, they
;;; are like "http://localhost:8888/pax:clhs", so we need an extra /.
(defun finalize-pax-url (url)
  (if (eq *subformat* :w3m)
      url
      (format nil "/~A" url)))

(defun target-uri (target)
  (let ((target-page (target-page target)))
    (typecase target-page
      (null
       (finalize-pax-url (dref-to-pax-url (target-dref target))))
      (string
       target-page)
      (t
       (let ((target-page-definitions (page-definitions target-page))
             (target-page-uri-fragment (page-uri-fragment target-page)))
         ;; Don't generate anchors when linking to the first
         ;; definition on the page.
         (if (and (xref= (target-dref target)
                         (first target-page-definitions))
                  target-page-uri-fragment)
             (if (eq target-page *page*)
                 ;; "xxx.html"
                 (format nil "~A.~A" (pathname-name target-page-uri-fragment)
                         (pathname-type target-page-uri-fragment))
                 ;; "../xxx.html"
                 (relative-page-uri-fragment target-page *page*))
             (format nil "~A#~A"
                     (if (eq target-page *page*)
                         ""
                         (relative-page-uri-fragment target-page *page*))
                     (anchor-id (target-dref target)))))))))

(defun relative-page-uri-fragment (page definition-page)
  (let ((fragment (page-uri-fragment page))
        (reference-fragment (page-uri-fragment definition-page)))
    (assert (and fragment reference-fragment))
    (relativize-pathname fragment reference-fragment)))


(defsection @markdown-support (:title "Markdown Support")
  "@MARKDOWN in docstrings and titles is processed with the @3BMD library."
  (@markdown-in-docstrings section)
  (@markdown-in-titles section)
  (@markdown-syntax-highlighting section)
  (@mathjax section))

(defsection @markdown-in-docstrings (:title "Markdown in Docstrings")
  """[ strip-docstring-indent function][docstring]

  /MARKDOWN-REFLINK-DEFINITIONS

  [ sanitize-aggressively-p function][docstring]

  - [ round-up-indentation function][docstring]
  - [ escape-html-in-docstring function][docstring]
  - [ escape-heading-in-docstring function][docstring]""")

(defun sanitize-aggressively-p ()
  "Docstrings of definitions that do not have a HOME-SECTION and are
  not PAX constructs themselves (e.g. SECTION, GLOSSARY-TERM, NOTE) are
  assumed to have been written with no knowledge of PAX and to conform
  to Markdown only by accident. These docstrings are thus sanitized
  more aggressively."
  (and (null *section*)
       ;; This is implicit in the above, but docstrings passed
       ;; directly to DOCUMENT are not treated aggressively.
       *dref-being-documented*
       (not (typep *dref-being-documented* '(or glossary-term-dref note-dref)))
       (null (home-section *dref-being-documented*))))

(defvar *document-docstring-key* nil)

(defun/auto document-docstring (docstring stream &key (indentation "    ")
                                exclude-first-line-p (paragraphp t))
  "Write DOCSTRING to STREAM, [sanitizing the Markdown]
  [@markdown-in-docstrings] in it, performing @CODIFICATION and
  @LINKING, finally prefixing each line with INDENTATION. The prefix
  is not added to the first line if EXCLUDE-FIRST-LINE-P. If
  PARAGRAPHP, then add a newline before and after the output."
  (when (and docstring
             (not (equal docstring ""))
             ;; If the output is going to /dev/null, then skip this
             ;; operation because it's costly.
             (not *first-pass*))
    (when-let (docstring (funcall (or *document-docstring-key* #'identity)
                                  docstring))
      (let ((docstring (sanitize-docstring
                        docstring :aggressivep (sanitize-aggressively-p))))
        (if (and exclude-first-line-p (plusp (length indentation)))
            (let ((reindented (prefix-lines
                               indentation
                               (codify-and-link docstring)
                               :exclude-first-line-p exclude-first-line-p)))
              (when (plusp (length docstring))
                (if paragraphp
                    (format stream "~%~A~&" reindented)
                    (format stream "~A" reindented))))
            (write-markdown-pt (codify-and-link-tree
                                (parse-markdown docstring))
                               paragraphp (floor (length indentation) 4)
                               stream))))))


(defsection @markdown-in-titles (:title "Markdown in Titles")
  (@title glossary-term)
  "Titles undergo @CODIFICATION and may be a single paragraph
  containing explicit @MARKDOWN/INLINE-CODE, @MARKDOWN/EMPHASIS,
  @MARKDOWN/IMAGEs, inline @MATHJAX and HTML entities (e.g. `&quot;`).
  Other kinds of Markdown markup and block elements are not allowed."
  (doctitle function))

(define-glossary-term @markdown/emphasis
    (:title "Markdown emphasis"
     :url "https://daringfireball.net/projects/markdown/syntax#em"))

(define-glossary-term @markdown/image
    (:title "Markdown image"
     :url "https://daringfireball.net/projects/markdown/syntax#img"))

(define-glossary-term @title (:title "title")
  "A title is a STRING associated with a DREF::@DEFINITION (e.g. with
  the TITLE argument of DEFSECTION or DEFINE-GLOSSARY-TERM). Titles
  are accessible via DOCTITLE and processed according to
  @MARKDOWN-IN-TITLES.")

(defun/auto doctitle (object)
  "Return the @TITLE of OBJECT if it has one or NIL. For
  @CODIFICATION, the title is interpreted in the package returned by
  DOCSTRING. DOCTITLE can be extended via DOCTITLE*."
  (nth-value-or-with-obj-or-def (object 0)
    (doctitle* object)))

(defmethod doctitle* ((section section))
  (section-title section))

(defmethod doctitle* ((glossary-term glossary-term))
  (glossary-term-title glossary-term))

(defvar *document-title-cache*)

;;; *PACKAGE* and *READTABLE* is assumed to be set up.
(defun document-title (string &key deemph (format :markdown) dref)
  (let ((tree (if (boundp '*document-title-cache*)
                  (or (gethash string *document-title-cache*)
                      (setf (gethash string *document-title-cache*)
                            (codify (parse-markdown string)
                                    :leave-autolink-escape nil)))
                  (codify (parse-markdown string)
                          :leave-autolink-escape nil))))
    (setq tree (check-title-parse-tree tree string :deemph deemph :dref dref))
    (if format
        (print-markdown tree nil :format format)
        (or tree
            ;; Return non-NIL for the empty string.
            '((:plain ""))))))

;;; Sets up *PACKAGE* and *READTABLE*.
(defun document-definition-title (dref &key deemph (format :markdown))
  (when-let (title (doctitle dref))
    (with-dref-doc-package-and-readtable (dref)
      (document-title title :deemph deemph :format format :dref dref))))

(defun check-title-parse-tree (tree title &key deemph dref)
  (flet ((fail ()
           (warn 'title-parsing-failure :tag (first tree) :title title)
           (return-from check-title-parse-tree
             (parse-markdown (prin1-to-string* (dref-name dref))))))
    (unless (and (listp tree)
                 (= (length tree) 1)
                 (parse-tree-p (first tree) :plain))
      (fail))
    (cdar (transform-tree
           (lambda (parent tree)
             (declare (ignore parent))
             (cond ((atom tree)
                    tree)
                   ((and deemph
                         (member (first tree) '(:emph :strong)))
                    (values (rest tree) t t))
                   ((or (listp (first tree))
                        (member (first tree) '(:plain :emph :strong :code
                                               :entity :image :explicit-link
                                               :math-inline-1 :math-inline-2
                                               :math-inline-3)))
                    (values tree t))
                   (t
                    (fail))))
           tree))))

(define-condition title-parsing-failure (warning condition-context-mixin)
  ((tag :initarg :tag :reader title-parsing-failure-tag)
   (title :initarg :title :reader title-parsing-failure-title))
  (:report print-title-parsing-failure))

(defun print-title-parsing-failure (title-parsing-failure stream)
  (let* ((c title-parsing-failure)
         (tag (title-parsing-failure-tag c))
         (title (title-parsing-failure-title c)))
    (format stream
            "~@<Unexpected tag ~S in the parse tree of title ~S. ~
            This means that the title does not follow the rules in ~S~:@>"
            tag title '@markdown-in-titles)))


(defsection @markdown-syntax-highlighting (:title "Syntax Highlighting")
  "For syntax highlighting, GitHub's @FENCED-CODE-BLOCKS Markdown
  extension to mark up code blocks with triple backticks is enabled so
  all you need to do is write:

      ```elisp
      (defun foo ())
      ```

  to get syntactically marked up HTML output. Copy `src/style.css`
  from PAX and you are set. The language tag, `elisp` in this example,
  is optional and defaults to `common-lisp`.

  See the documentation of @3BMD and @COLORIZE for the details.")

(define-glossary-term @3bmd (:title "3BMD" :url "https://github.com/3b/3bmd"))

(define-glossary-term @colorize
    (:title "Colorize" :url "https://github.com/redline6561/colorize/"))

(define-glossary-term @fenced-code-blocks
    (:title "fenced code blocks"
     :url "https://help.github.com/articles/github-flavored-markdown#fenced-code-blocks"))

(defsection @mathjax (:title "MathJax")
  """Displaying pretty mathematics in TeX format is supported via MathJax.

  - _Inline_

      It can be done inline (within a paragraph):

          Pretty, eh? $\int_0^\infty e^{-x^2} dx=\frac{\sqrt{\pi}}{2}$ Yes.

      which is displayed as

      Pretty, eh? $\int_0^\infty e^{-x^2} dx=\frac{\sqrt{\pi}}{2}$ Yes.

      To avoid rendering `between $5 and $6` with inline math, both
      the opening and the closing `$` character must be followed /
      preceded by a non-space character. This agrees with Pandoc.

      Alternatively, the ``$`x_0`$`` syntax may be used (renders as
      $`x_0`$), which has no restriction on spacing.

  - _Block_

      The `$$` is supported as a block element:

          Pretty, eh?

          $$\int_0^\infty e^{-x^2} dx=\frac{\sqrt{\pi}}{2}$$

          Yes.

      which will be rendered in its own paragraph:

      Pretty, eh?

      $$\int_0^\infty e^{-x^2} dx=\frac{\sqrt{\pi}}{2}$$

      Yes.

      `$$` is also legal to use inline, but it's not recommended as it
      gets rendered inline on GitHub but as display math in
      @PDF-OUTPUT.

  MathJax will leave inline code (e.g. those between single backticks)
  and code blocks (triple backticks) alone. Outside code, use
  `<span>$</span>` to scare MathJax off.

  Escaping all those backslashes in TeX fragments embedded in Lisp
  strings can be a pain. @PYTHONIC-STRING-READER can help with that.""")

(define-glossary-term @pythonic-string-reader
    (:title "Pythonic String Reader"
     :url "https://github.com/smithzvk/pythonic-string-reader"))


;;;; Automatic markup of symbols

;;; Take a string in Markdown format. Handle the DOCSTRING locative,
;;; markup symbols as code (if *DOCUMENT-UPPERCASE-IS-CODE*), autolink
;;; (if *DOCUMENT-LINK-SECTIONS*, *DOCUMENT-LINK-CODE*) and always
;;; handle explicit links with locatives (e.g. [FOO][function]).
;;; Finally handle *DOCUMENT-BASE-URL* and return the transformed
;;; string.
(defun codify-and-link (string)
  (with-output-to-string (s)
    (print-markdown (codify-and-link-tree (parse-markdown string)) s)))

(defun codify-and-link-tree (tree)
  (let ((tree (include-docstrings tree)))
    (cond (*format*
           (add-base-url (link (codify tree))))
          (t
           ;; @DUMMY-OUTPUT
           (map-markdown-parse-tree '(3bmd-code-blocks::code-block)
                                    '(:code :verbatim :image :mailto :reference
                                      :raw-html)
                                    nil #'translate-code-block tree)
           ()))))


;;;; Including docstrings

(defun include-docstrings (parse-tree)
  (map-markdown-parse-tree (list :reference-link) () nil
                           #'translate-docstring-links parse-tree))

;;; This is the first of the translator functions, which are those
;;; passed to MAP-MARKDOWN-PARSE-TREE. See TRANSFORM-TREE for the
;;; semantics the return values.
(defun translate-docstring-links (parent tree)
  """Includes the parse tree of the Markdown [DOCSTRING][function] of a
  definition in the parse tree of a docstring when generating
  documentation. It has no source location information and only works
  as an explicit link. This construct is intended to allow docstrings
  to live closer to their implementation, which typically involves a
  non-exported definition.

  ```cl-transcript (:dynenv pax-std-env)
  (defun div2 (x)
    "X must be [even* type][docstring]."
    (/ x 2))

  (deftype even* ()
    "an even integer"
    '(satisfies evenp))

  (document #'div2)
  .. - [function] DIV2 X
  ..
  ..     X must be an even integer.
  ..
  ```"""
  (declare (ignore parent))
  (assert (parse-tree-p tree :reference-link))
  (let ((label (pt-get tree :label))
        (definition (parse-tree-to-text (pt-get tree :definition) :deemph t)))
    (nth-value-or 0
      (when (eq (parse-locative definition) 'docstring)
        (let ((label-string (parse-tree-to-text label :deemph t)))
          (nth-value-or 0
            (if-let (dref (parse-dref label-string))
              (translate-dref-docstring dref)
              (warn "~@<Including ~S failed because ~S cannot be ~Sd.~:@>"
                    'docstring label-string 'locate))
            (values '("") t t))))
      tree)))

(defun translate-dref-docstring (dref)
  (multiple-value-bind (docstring package) (docstring dref)
    (cond (docstring
           (values (or (let ((*package* (or package *package*)))
                         (parse-markdown (sanitize-docstring docstring)))
                       '(""))
                   ;; Detecting circular includes would be hard
                   ;; because the `recurse' return value is handled in
                   ;; the caller of this function.
                   t t))
          (t
           (warn "~@<Including the ~S of ~S failed because it is NIL.~:@>"
                 'docstring dref)))))


(defsection @codification (:title "Codification")
  (*document-uppercase-is-code* variable)
  (@codifiable glossary-term)
  (@interesting glossary-term)
  (*document-downcase-uppercase-code* variable))

(defvar/auto *document-uppercase-is-code* t
  """When true, @INTERESTING @NAMEs extracted from @CODIFIABLE @WORDs
  are marked up as code with backticks. For example, this docstring

      "T PRINT CLASSes SECTION *PACKAGE* MGL-PAX ASDF
      CaMeL Capital"

  is equivalent to this:

      "`T` `PRINT` `CLASS`es `SECTION` `*PACKAGE*` `MGL-PAX` `ASDF`
      CaMel Capital"

  and renders as

  `T` `PRINT` `CLASS`es `SECTION` `MGL-PAX` `ASDF` CaMel Capital

  where the links are added due to *DOCUMENT-LINK-CODE*.

  [handle-codification-escapes function][docstring]""")

(define-glossary-term @codifiable (:title "codifiable")
  "A @WORD is _codifiable_ if

  - it has a single uppercase character (e.g. it's `\\\\T`) and no
    lowercase characters at all, or

  - there is more than one uppercase character and no lowercase
    characters between them (e.g. `\\CLASSes`, `\\unREADable`,
    `\\CLASS-NAMEs` but not `\\Classes` or `\\aTe`).")

(defun codifiable-word-p (string)
  (declare (type simple-string string)
           (optimize speed))
  (and
   ;; Check that it's a @WORD too.
   (loop for char across string
         never (whitespacep char))
   (uppercase-core-bounds string)))

(define-glossary-term @interesting (:title "interesting")
  "A @NAME is _interesting_ if

  - it names a symbol external to its package, or

  - it is at least 3 characters long and names an interned symbol, or

  - it names a @LOCAL-DEFINITION.

  See @PACKAGE-AND-READTABLE.")

(defun interesting-name-p (raw name)
  (or (and (symbolp name)
           (or (<= 3 (length raw))
               (external-symbol-p name)))
      (has-local-definition-p name)))

;;; The core of the implementation of *DOCUMENT-UPPERCASE-IS-CODE*.
;;;
;;; This is called by MAP-WORDS so the return values are NEW-TREE,
;;; SLICE. Also called by TRANSLATE-EMPH that expects only a single
;;; return value, the new tree.
(defun translate-uppercase-word (parent tree word)
  (declare (ignore parent))
  (let ((emph (and (parse-tree-p tree :emph)
                   (= (length tree) 2)))
        (codifiablep (codifiable-word-p word)))
    (nth-value-or 0
      (handle-codification-escapes emph codifiablep word)
      (cond ((or (not *document-uppercase-is-code*)
                 (not codifiablep))
             ;; Don't change anything.
             nil)
            (emph
             (nth-value-or 0
               (codify-uppercase-word (format nil "*~A*" word))
               (multiple-value-bind (new-tree slicep)
                   (codify-uppercase-word (format nil "~A" word))
                 (when new-tree
                   (if slicep
                       `(:emph ,@new-tree)
                       `(:emph ,new-tree))))))
            (t
             (codify-uppercase-word word))))))

(defun handle-codification-escapes (emph codifiablep word)
  """To suppress codification, add a backslash to the beginning of the
  a @CODIFIABLE word or right after the leading `\\*` if it would
  otherwise be parsed as Markdown emphasis:

      "\\SECTION *\\PACKAGE*"

  The number of backslashes is doubled above because that's how the
  example looks in a docstring. Note that the backslash is discarded
  even if *DOCUMENT-UPPERCASE-IS-CODE* is false."""
  (cond ((and emph codifiablep (eql #\\ (first-elt word)))
         ;; E.g. "*\\DOCUMENT-NORMALIZE-PACKAGES*"
         ;; -> (:EMPH "DOCUMENT-NORMALIZE-PACKAGES")
         (values (list `(:emph ,(subseq word 1))) t))
        ((and codifiablep (eql #\\ (first-elt word)))
         ;; Discard the leading backslash escape.
         ;; E.g. "\\MGL-PAX" -> "MGL-PAX"
         (values (list (subseq word 1)) t))))

;;; Find the [approximately] longest @NAME in WORD. Return a 3BMD
;;; parse tree fragment with that substring marked up as code and the
;;; suffixes downcased (to turn CLASSES into `CLASS`es).
;;;
;;; Handles the rules laid out in *DOCUMENT-UPPERCASE-IS-CODE* not
;;; already handled in the caller TRANSLATE-UPPERCASE-WORD. Trims
;;; separators and depluralizes.
(defun codify-uppercase-word (word)
  (declare (type simple-string word))
  (when-let (match (parse-uppercase-word word))
    (destructuring-bind (raw name) match
      (when (interesting-name-p raw name)
        (let ((pos (search raw word :test #'char-equal)))
          (assert pos)
          (values `(,@(when (plusp pos)
                        `(,(subseq word 0 pos)))
                    (:code ,(maybe-downcase raw))
                    ,@(let ((tail-pos (+ pos (length raw))))
                        (when (< tail-pos (length word))
                          ;; CLASSES -> `CLASS`es
                          `(,(string-downcase (subseq word tail-pos))))))
                  t))))))

(defun parse-uppercase-word (word)
  (flet ((match (raw name)
           (declare (optimize speed (space 0) (debug 0))
                    (type simple-string raw))
           (when (and (notany #'lower-case-p raw)
                      (interesting-name-p raw name))
             (list raw name))))
    (find-name #'match word :pass-raw t :trim t :depluralize t)))

(defvar *leave-autolink-escape* nil)

;;; Handle *DOCUMENT-UPPERCASE-IS-CODE* in normal strings and :EMPH
;;; (to recognize *VAR*). Also, perform consistency checking of
;;; cl-transcript code blocks (see @TRANSCRIBING-WITH-EMACS).
(defun codify (parse-tree &key (leave-autolink-escape t))
  (let ((*leave-autolink-escape* leave-autolink-escape))
    (map-markdown-parse-tree
     (list :emph '3bmd-code-blocks::code-block :reference-link :explicit-link
           :code)
     '(:code :verbatim 3bmd-code-blocks::code-block
       :image :mailto :reference :raw-html
       :math-inline-1 :math-inline-2 :math-inline-3)
     t
     #'translate-to-code
     parse-tree)))

(defun translate-to-code (parent tree)
  (cond ((stringp tree)
         (let ((string tree))
           (values (map-words string
                              (lambda (string start end)
                                (let ((word (subseq string start end)))
                                  (translate-uppercase-word
                                   parent string word))))
                   ;; Don't recurse, do slice
                   nil t)))
        ((parse-tree-p tree :emph)
         (translate-emph parent tree))
        ((parse-tree-p tree '3bmd-code-blocks::code-block)
         (translate-code-block parent tree))
        ((or (parse-tree-p tree :reference-link)
             (parse-tree-p tree :explicit-link))
         (let ((replacement (copy-list tree)))
           (setf (pt-get replacement :label)
                 (codify (pt-get tree :label) :leave-autolink-escape nil))
           replacement))
        ((parse-tree-p tree :code)
         `(:code ,(maybe-downcase (second tree))))
        (t
         (error "~@<Unexpected tree type ~S.~:@>" (first tree)))))

;;; CODE-BLOCK looks like this:
;;;
;;;     (3BMD-CODE-BLOCKS::CODE-BLOCK :LANG "commonlisp" :CONTENT "42")
(defun translate-code-block (parent code-block)
  (declare (ignore parent))
  (let ((block-lang (getf (rest code-block) :lang)))
    (if (starts-with-subseq "cl-transcript" block-lang)
        (let ((transcript (getf (rest code-block) :content))
              (args-string (subseq block-lang (length "cl-transcript"))))
          (note /transcription-error-downgrade
            "When @BROWSING-LIVE-DOCUMENTATION, any errors signalled during
            transcription are downgraded to warnings."
            (with-errors-downgraded-when-browsing
                (:on-error `(3bmd-code-blocks::code-block
                             :lang "common-lisp"
                             :content ,transcript))
              (multiple-value-bind (dynenv expect output-lang args)
                  (parse-cl-transcribe-args args-string)
                (let ((*transcribe-check-consistency* t)
                      (*documentingp* nil))
                  ;; Check consistency and ignore the output.
                  (call-in-dynenv dynenv
                                  (lambda ()
                                    (check-cl-transcript expect transcript
                                                         args))))
                ;; The possibly manually tweaked (e.g. comments in
                ;; output) original goes to the output.
                `(3bmd-code-blocks::code-block
                  :lang ,(transcript-output-lang output-lang)
                  :content ,transcript)))))
        code-block)))

;;; Undo the :EMPH parsing for code references. E.g. (:EMPH "XXX") ->
;;; "*XXX*" if "*XXX*" is to be codified according to
;;; CODIFY-UPPERCASE-WORD-P.
(defun translate-emph (parent tree)
  (if (and (= 2 (length tree))
           (stringp (second tree)))
      (multiple-value-bind (new-tree slicep)
          (translate-uppercase-word parent tree (second tree))
        (if new-tree
            ;; Replace TREE with TRANSLATION, don't process
            ;; TRANSLATION again recursively.
            (values new-tree nil slicep)
            ;; Leave it alone, don't recurse, don't slice.
            (values tree nil nil)))
      ;; Tell MAP-MARKDOWN-PARSE-TREE to leave TREE unchanged,
      ;; recurse, don't slice.
      (values tree t nil)))


(defvar/auto *document-downcase-uppercase-code* nil
  """If true, then all @MARKDOWN/INLINE-CODE (e.g. `` `code` ``, _which
  renders as_ `\code`) /M-- including @CODIFICATION /M-- which has no
  lowercase characters is downcased in the output. Characters of
  literal strings in the code may be of any case. If this variable is
  :ONLY-IN-MARKUP and the output format does not support markup (e.g.
  it's :PLAIN), then no downcasing is performed. For example,

      `(PRINT "Hello")`

  is downcased to

      `(print "Hello")`

  because it only contains uppercase characters outside the string.
  However,

      `MiXed "RESULTS"`

  is not altered because it has lowercase characters.

  If the first two characters are backslashes, then no downcasing is
  performed, in addition to @ESCAPING-AUTOLINKING. Use this to mark
  inline code that's not Lisp.

      Press `\\M-.` in Emacs.""")

(define-glossary-term @markdown/inline-code
    (:title "Markdown inline code"
     :url "https://daringfireball.net/projects/markdown/syntax#code"))

(defun/auto downcasingp ()
  (or (and *document-downcase-uppercase-code*
           (not (eq *document-downcase-uppercase-code*
                    :only-in-markup)))
      (and (eq *document-downcase-uppercase-code*
               :only-in-markup)
           (not (eq *subformat* :plain)))))

(defun prin1-to-string* (object)
  (let ((*print-case* (if (downcasingp)
                          :downcase
                          :upcase)))
    (prin1-to-string object)))

(defun princ-to-string* (object)
  (let ((*print-case* (if (downcasingp)
                          :downcase
                          :upcase)))
    (princ-to-string object)))

(defun/auto prin1-to-markdown
    (object &key (escape-inline t) (escape-mathjax t) (escape-html t)
            (escape-block t))
  "Like PRIN1-TO-STRING, but bind *PRINT-CASE* depending on
  *DOCUMENT-DOWNCASE-UPPERCASE-CODE* and *FORMAT*, and
  ESCAPE-MARKDOWN."
  (escape-markdown (prin1-to-string* object)
                   :escape-inline escape-inline :escape-mathjax escape-mathjax
                   :escape-html escape-html :escape-block escape-block))

(defun maybe-downcase (string)
  (if *leave-autolink-escape*
      (cond ((starts-with-subseq "\\\\" string)
             ;; Leave one backslash to escape autolinking in
             ;; TRANSLATE-TO-LINKS.
             (subseq string 1))
            ((downcasingp)
             (downcase-all-uppercase-code string))
            (t
             string))
      (cond ((starts-with-subseq "\\\\" string)
             (subseq string 2))
            ((starts-with-subseq "\\" string)
             (if (downcasingp)
                 (downcase-all-uppercase-code (subseq string 1))
                 (subseq string 1)))
            (t
             (if (downcasingp)
                 (downcase-all-uppercase-code string)
                 string)))))

(defun maybe-downcase-all-uppercase-code (string)
  (if (downcasingp)
      (downcase-all-uppercase-code string)
      string))

(defun downcase-all-uppercase-code (string)
  (with-output-to-string (s)
    (map-code-chars (lambda (char escaped in-string)
                      (when (and (not in-string)
                                 (lower-case-p char))
                        (return-from downcase-all-uppercase-code string))
                      (when escaped
                        (write-char #\\ s))
                      (if in-string
                          (write-char char s)
                          (write-char (char-downcase char) s)))
                    string)))

(defun map-code-chars (fn string)
  (let ((in-string nil)
        (escaped nil))
    (loop for char across string
          do (cond (escaped
                    (funcall fn char t in-string)
                    (setq escaped nil))
                   ((eq char #\\)
                    (setq escaped t))
                   ((eq char #\")
                    (funcall fn char nil in-string)
                    (setq in-string (not in-string)))
                   (t
                    (funcall fn char nil in-string))))))


(defsection @linking (:title "Linking")
  """PAX supports linking to DREF::@DEFINITIONS either with
  explicit @REFLINKs or with @AUTOLINKs.

  When generating offline documentation, only the definitions in
  @DOCUMENTABLE may be @LINKABLE, but when
  @BROWSING-LIVE-DOCUMENTATION, everything is linkable as
  documentation is generated on-demand.

  Many examples in this section link to standard Common Lisp
  definitions. In the offline case, these will link to [external
  \URLs][*DOCUMENT-HYPERSPEC-ROOT*], while in the live case to
  disambiguation pages that list the definition in the running Lisp
  and in the HyperSpec.

  _Invoking [`\\M-.`][@navigating-in-emacs section] on WORD or NAME in
  any of the following examples will disambiguate based on the textual
  context, determining the locative._ This is because navigation and
  linking use the same @PARSING algorithm, although linking is a bit
  more strict about trimming, depluralization, and it performs
  @FILTERING-LINKS. On the other hand, `\\M-.` cannot visit the
  [CLHS][locative] references because there are no associated source
  locations."""
  (@stable-printed-locative glossary-term)
  (@reflink section)
  (@autolink section)
  (@linking-to-the-hyperspec section)
  (@linking-to-sections section)
  (@filtering-links section)
  (@link-format section))

(define-glossary-term @stable-printed-locative
    (:title "stable printed locative")
  "The @LINK-FORMAT relies on DREF::@DEFINITIONS having a unique
  textual representation that doesn't change. More concretely, if
  PRIN1 under WITH-STANDARD-IO-SYNTAX but with *PRINT-READABLY* NIL
  produces the same unique string deterministically, then linking to
  DREF::@DEFINITIONS works even with non-readable locatives. The
  uniqueness condition requires that if two definitions are different
  under XREF=, then their textual representations are also different.

  On the other hand, for example, a method involving an EQL
  specializer with an object printed with PRINT-UNREADABLE-OBJECT
  :IDENTITY T does not produce a stable string and links will break.")


(defsection @filtering-links (:title "Filtering Links")
  (*document-link-code* variable)
  (@possibly-linkable glossary-term)
  ;; FIXME: This is misplaced as it applies to sections as well. Maybe
  ;; *DOCUMENT-LINK-SECTIONS* belongs here.
  (@linkable glossary-term)
  (@specific-link section)
  (@unspecific-link section))

(defvar/auto *document-link-code* t
  """Whether definitions of things other than SECTIONs
  are allowed to be @LINKABLE.""")

(defvar *linked-names*)

;;; Handle *DOCUMENT-LINK-CODE* (:CODE for `SYMBOL` and
;;; :REFERENCE-LINK for [symbol][locative]). Don't hurt other links.
(defun link (parse-tree)
  (let ((*linked-names* ()))
    (map-markdown-parse-tree '(:code :reference-link)
                             '(:explicit-link :image :mailto :raw-html)
                             nil
                             (rcurry #'translate-to-links)
                             parse-tree)))

(defun translate-to-links (parent tree)
  (nth-value-or 0
    (maybe-unescape-or-autolink parent tree)
    (maybe-translate-reflink tree)
    (assert nil)))

(define-glossary-term @linkable (:title "linkable")
  "When a reference is encountered to DREF::@DEFINITION D
  while processing documentation for some page C, we say that
  definition D is _linkable_ (from C) if

  - D denotes a SECTION and *DOCUMENT-LINK-SECTIONS* is true, or
  - D does not denote a SECTION and *DOCUMENT-LINK-CODE* is true

  ... and

  - we are @BROWSING-LIVE-DOCUMENTATION, or
  - D is an external definition ([CLHS][locative] or denotes a
    [GLOSSARY-TERM][class] with a [URL][define-glossary-term]), or
  - D has a page and it's C, or
  - D has a page that's relativizable to C.

  In the above, _D's page_ is the last of the pages in the
  @DOCUMENTABLE to which D's documentation is written (see :OBJECTS in
  @PAGES), and we say that a page is _relativizable_ to another if it
  is possible to construct a relative link between their
  :URI-FRAGMENTs.")

;;; See if we are allowed to link to DREF and that we know how to.
(defun linkable-dref-p (dref &key page)
  (let ((dref (redirect dref)))
    (and (if (typep dref 'section-dref)
             *document-link-sections*
             *document-link-code*)
         (linkable-page-p (or page (definition-page dref))))))

(defun linkable-page-p (page)
  (or
   ;; "pax:" URLs are always linkable.
   (null page)
   ;; Intrapage links always work.
   (eq *page* page)
   ;; Absolute URLs always work.
   (stringp page)
   ;; PAGE is a PAGE structure. We need to know the
   ;; URI-FRAGMENT of both pages. See
   ;; RELATIVE-PAGE-URI-FRAGMENT.
   (and (page-uri-fragment *page*)
        (page-uri-fragment page))))

(defun linkablep (target)
  (linkable-dref-p (target-dref target) :page (target-page target)))

(defun linkable-drefs (drefs)
  (remove-if-not #'linkable-dref-p drefs))

(defun drefs-to-targets (drefs)
  ;; FIND-TARGET may fall back on the CLHS definition, not knowing if
  ;; that CLHS definition is already present.
  (delete-duplicate-xrefs (loop for dref in drefs
                                for target = (find-target dref)
                                when (and target (linkablep target))
                                  collect target)
                          :key #'target-dref))

(define-glossary-term @possibly-linkable (:title "possibly linkable")
  "A definition is said to be possibly linkable in the context of a
  currently executing call to DOCUMENT if

  - we are LIVEP, or

  - the definition identifies an external resource (e.g. it has a
    [CLHS][locative]), or

  - the definition is reachable from the @DOCUMENTABLE argument of
    DOCUMENT (see also *BROWSE-CONTEXT*).")

(defun possibly-linkable-p (dref)
  (and (boundp '*targets*)
       (let ((dref (redirect dref)))
         (or (livep)
             (external-dref-p dref)
             (typep dref 'dislocated-dref)
             (get-target (dref-ht-key dref))))))

(defsection @specific-link (:title "Specific Link")
  """Specific links are those @REFLINKs and @AUTOLINKs that have a
  single DREF::@LOCATIVE and therefore at most a single matching
  DREF::@DEFINITION. These are @SPECIFIC-REFLINK,
  @SPECIFIC-REFLINK-WITH-TEXT and @SPECIFIC-AUTOLINK.

  A specific link to a @LINKABLE definition produces a link in the
  output. If the definition is not linkable, then the output will
  contain only what would otherwise be the link text.""")

;;; Get the definitions for NAME and LOCATIVE. We expressly want to
;;; avoid depending on what we can link to because what is @LINKABLE
;;; is not predictable (consider PAX World and the value of
;;; *DOCUMENT-LINK-TO-HYPERSPEC*).
(defun specific-link-dref (name locative)
  (if (eq (locative-type locative) 'argument)
      (xref name 'dislocated)
      (let ((dref (dref name locative nil)))
        (when dref
          (setq dref (redirect dref)))
        (substitute-clhs-for-missing-standard-definition
         (or dref (dref name `(docover ,locative) nil))
         name locative))))

(defun dref-to-targets/specific (dref)
  (drefs-to-targets
   (maybe-filter-clhs-drefs
    (resolve-redirects (list dref)))))

(defsection @unspecific-link (:title "Unspecific Link")
  """Unspecific links are those @REFLINKs and @AUTOLINKs that do not
  specify a DREF::@LOCATIVE and match all [definitions][dref class]
  with a name. These are @UNSPECIFIC-REFLINK,
  @UNSPECIFIC-REFLINK-WITH-TEXT and @UNSPECIFIC-AUTOLINK.

  To make the links predictable and manageable in number, the
  following steps are taken.

  1. [filter-string-based-drefs function][docstring]

  2. /FILTER-CLHS-FOR-STUFF-BEING-DOCUMENTED

  3. [filter-locative-drefs function][docstring]

  4. Non-[@LINKABLE][] definitions are removed.

  5. [filter-setf-targets function][docstring]

  6. [filter-method-targets function][docstring]

  If at most a single definition remains, then the output is the same
  as with a @SPECIFIC-LINK.

  If multiple definitions remain, then the link text is output
  followed by a number of numbered links, one to each definition. When
  @BROWSING-LIVE-DOCUMENTATION, ambiguities can be much more frequent;
  and thus a single disambiguation page is linked to instead (but see
  *BROWSE-CONTEXT*).""")

;;; Get the DEFINITIONS* for NAME. This includes ARGUMENTs (which
;;; depend on the documentation context via *LOCAL-DEFINITIONS*) and
;;; CLHS.
(defun unspecific-link-definitions* (name)
  ;; Although this is called only through FIND-NAME with :SYMBOLS-ONLY
  ;; T, we still need to remove string-based definitions due to e.g.
  ;; (DREF 'MGL-PAX 'PACKAGE).
  (filter-string-based-drefs (definitions* name)))

(defun drefs-to-targets/unspecific (drefs)
  (filter-method-targets
   (filter-setf-targets
    (drefs-to-targets
     (filter-locative-drefs
      (maybe-filter-clhs-drefs
       (resolve-redirects drefs)))))))

(defun resolve-redirects (drefs)
  (delete-duplicate-xrefs (mapcar #'redirect drefs)))

(defun filter-string-based-drefs (drefs)
  "Definitions that are not symbol-based (i.e. whose DREF-NAME
  is not a symbol) are filtered out to prevent unrelated
  [PACKAGE][locative]s, [ASDF:SYSTEM][locative]s and [CLHS][locative]
  sections from cluttering the documentation without the control
  provided by importing symbols."
  (remove-if #'string-based-dref-p drefs))

(defun string-based-dref-p (dref)
  (stringp (dref-name dref)))

(defun filter-setf-targets (targets)
  "If there is a definition with a non-SETF locative, then all
  definitions with a SETF locative are filtered out."
  (flet ((setf-target-p (target)
           (let ((dref (target-dref target)))
             (or (typep dref 'setf-dref)
                 (and (typep dref 'clhs-dref)
                      (member (locative-type (dref-locative-args dref))
                              '(setf setf-function setf-generic-function)))))))
    (when (find-if-not #'setf-target-p targets)
      (setq targets (remove-if #'setf-target-p targets)))
    targets))

(defun filter-method-targets (targets)
  "If the definitions include a [GENERIC-FUNCTION][locative], then
  all definitions with LOCATIVE-TYPE [METHOD][locative],
  [ACCESSOR][locative], [READER][locative] and [WRITER][locative] are
  removed to avoid linking to a possibly large number of methods."
  (flet ((non-method-targets ()
           (remove-if (lambda (target)
                        (typep (target-dref target) 'method-dref))
                      targets)))
    (cond
      ;; If in doubt, prefer the generic function to methods.
      ((find 'generic-function targets :key #'target-locative-type)
       (non-method-targets))
      ;; No generic function, prefer non-methods to methods.
      ((non-method-targets))
      (t
       targets))))

(defun target-locative-type (target)
  (dref-locative-type (target-dref target)))

(defun filter-locative-drefs (drefs)
  "All references with LOCATIVE-TYPE LOCATIVE are filtered out."
  (remove 'locative drefs :key #'dref-locative-type))


(defsection @reflink (:title "Reflink")
  """The @MARKDOWN/REFLINK syntax `[label][id]` is
  repurposed for linking to DREF::@DEFINITIONS. In the following, we
  discuss the various forms of reflinks."""
  (@specific-reflink section)
  (@specific-reflink-with-text section)
  (@unspecific-reflink section)
  (@unspecific-reflink-with-text section)
  (@markdown-reflink section)
  (@unresolvable-reflinks section))

(defun maybe-translate-reflink (tree)
  (when (eq :reference-link (first tree))
    (if (or (pt-get tree :definition) (pt-get tree :tail))
        (translate-reflink tree)
        ;; (:REFERENCE-LINK :LABEL ("xxx") :TAIL NIL), the parse of [xxx].
        (values `(:plain "[" ,@(pt-get tree :label) "]") t nil))))

;;; This translator handles :REFERENCE-LINK nodes:
;;;
;;; - those with an explicit locative (:REFERENCE-LINK :LABEL ((:CODE
;;;   "SOMETHING")) :DEFINITION ("function")), the parse of
;;;   [`SOMETHING`][function],
;;;
;;; - and those with no locative (:REFERENCE-LINK :LABEL ((:CODE
;;;   "SOMETHING")) :TAIL "[]"), the parse of [`SOMETHING`][].
(defun translate-reflink (reflink)
  (multiple-value-bind (targets title-override replacement-tree)
      (dissect-reflink reflink)
    (cond (replacement-tree
           ;; A non-PAX link like [something][user-defined-id] or
           ;; [something] or the return value of
           ;; SIGNAL-UNRESOLVABLE-REFLINK.
           (values replacement-tree nil t))
          (t
           (dolist (target targets)
             (pushnew (dref-name (target-dref target)) *linked-names*
                      :test #'equal))
           (values (targets-to-tree (or title-override (pt-get reflink :label))
                                    title-override targets)
                   nil t)))))

(defun dissect-reflink (reflink)
  (assert (parse-tree-p reflink :reference-link))
  (destructuring-bind (&key label definition tail) (rest reflink)
    (let* ((empty-definition-p (and (zerop (length definition))
                                    (or (null tail)
                                        (equal tail "[]"))))
           (definition (trim-whitespace
                        (parse-tree-to-text definition :deemph t)))
           (locative-from-def (and definition (parse-locative definition)))
           (label-string (trim-whitespace
                          (parse-tree-to-text label :deemph nil))))
      (multiple-value-bind (targets foundp label)
          (nth-value-or 1
            (when (and label-string locative-from-def)
              (specific-reflink label-string locative-from-def))
            (when (and definition (null locative-from-def))
              (specific-reflink-with-text label definition))
            (when (and label-string empty-definition-p)
              (unspecific-reflink label-string))
            (when (null locative-from-def)
              (unspecific-reflink-with-text label definition)))
        (if foundp
            (values targets label)
            (values nil nil
                    ;; [][xxx], [print][], [xxx][clhs] and
                    ;; [Try][try::@try-manual section] are almost
                    ;; definitely PAX links.
                    (if (or empty-definition-p
                            locative-from-def
                            (find-if #'whitespacep definition))
                        (signal-unresolvable-reflink reflink locative-from-def)
                        (list reflink))))))))

;;; Substitute a CLHS definition for standard stuff that's missing in
;;; the running Lisp. If we didn't do this, then:
;;;
;;; - "EQL type" could link to both (EQL TYPE) and (EQL FUNCTION) if
;;;   (EQL TYPE) were not defined in the Lisp (because AUTOLINK would
;;;   fall back on UNSPECIFIC-AUTOLINK.
;;;
;;; - [CONS][function] could link to (CON FUNCTION) if defined (via
;;;   FIND-NAME depluralizing).
;;;
;;; However, if *DOCUMENT-LINK-TO-HYPERSPEC* is NIL, this substitution
;;; must be later filtered out, but an explicit [EQL][(clhs type)]
;;; must be always kept, so we mark explicit CLHS links for
;;; MAYBE-FILTER-CLHS-DREFS.
(defun substitute-clhs-for-missing-standard-definition (dref name locative)
  (cond (dref
         (when (eq (dref-locative-type dref) 'clhs)
           (setf (clhs-dref-explicit-p dref) t))
         dref)
        (t
         (clhs-dref name locative))))


(defsection @specific-reflink (:title "Specific Reflink")
  """_Format:_ `[` [WORD][@WORD] `][` [LOCATIVE][locative] `]`

  The first @NAME in WORD (with depluralization) that forms a valid
  [DREF][class] with LOCATIVE is determined, and that definition is
  linked to. If there is no such DREF, then an UNRESOLVABLE-REFLINK
  warning is signalled.

  _Examples:_

  - ``[`EQL`][type]`` /RENDERS-AS [EQL][type]

  - `[EQL][type]` /RENDERS-AS [EQL][type]

  The Markdown link definition (i.e. `type` above) needs no backticks
  to mark it as code, but here and below, the second example relies on
  *DOCUMENT-UPPERCASE-IS-CODE* being true.""")

(defun specific-reflink (label-string locative-from-def)
  (when-let (xref (find-name (rcurry #'specific-link-dref locative-from-def)
                             label-string :depluralize t))
    (values (cond ((eq (xref-locative-type xref) 'dislocated)
                   (pushnew (xref-name xref) *linked-names* :test #'equal)
                   ())
                  (t
                   (dref-to-targets/specific xref)))
            t)))

(defsection @specific-reflink-with-text (:title "Specific Reflink with Text")
  """_Format:_ `[LINK TEXT][` [NAME][@name] [LOCATIVE][locative] `]`

  If NAME and LOCATIVE form a valid [DREF][class], then that
  definition is linked to with link text `LINK TEXT`. If there is no
  such DREF, then an UNRESOLVABLE-REFLINK warning is signalled.

  In this form, if NAME starts with `#\"`, then it's read as a string,
  else as a symbol.

  _Examples:_

  - `[see this][output-label restart]` /RENDERS-AS [see
    this][output-label restart]

  - `[see this]["MGL-PAX" package]` /RENDERS-AS [see this]["MGL-PAX" package]
  """)

(defun specific-reflink-with-text (label definition)
  (when-let (dref (parse-dref definition))
    (values (dref-to-targets/specific dref) t label)))

(defsection @unspecific-reflink (:title "Unspecific Reflink")
  """_Format:_ `[` [WORD][@WORD] `][]`

  The first @NAME in WORD (with depluralization, symbols only) that
  has some DEFINITIONS is determined, and those definitions are linked
  to. If no @NAME with any definition is found, then an
  UNRESOLVABLE-REFLINK warning is signalled.

  _Examples:_

  - single link: `[PRINT][]` /RENDERS-AS [PRINT][]

  - multiple links: `[OUTPUT-LABEL][]` /RENDERS-AS [OUTPUT-LABEL][]

  - no definitions: `[BAD-NAME][]` /RENDERS-AS BAD-NAME""")

(defun unspecific-reflink (label-string)
  (when-let (drefs (find-name #'unspecific-link-definitions* label-string
                              :symbols-only t :depluralize t))
    (values (drefs-to-targets/unspecific drefs) t)))

(defsection @unspecific-reflink-with-text
    (:title "Unspecific Reflink with Text")
  """_Format:_ `[LINK TEXT][` [NAME][@name] `]`

  The DEFINITIONS of NAME are determined, and those definitions are
  linked to. If NAME has no definitions, then an UNRESOLVABLE-REFLINK
  warning is signalled.

  _Examples:_

  - `[see this][print]` /RENDERS-AS [see this][print]

  - `[see this][output-label]` /RENDERS-AS [see this][output-label]""")

(defun unspecific-reflink-with-text (label definition)
  (when-let (drefs (find-name #'unspecific-link-definitions* definition
                              :symbols-only t))
    (values (drefs-to-targets/unspecific drefs) t label)))

(defsection @markdown-reflink (:title "Markdown Reflink")
  """_Format:_ `[label][id]`

  This is a normal @MARKDOWN/REFLINK if `id` is not a valid locative.

  ```cl-transcript (:dynenv pax-std-env)
  (dref:dref 'user-defined 'locative)
  .. debugger invoked on LOCATE-ERROR:
  ..   Could not locate USER-DEFINED LOCATIVE.
  ..   USER-DEFINED is not a valid locative type or locative alias.
  ```
  ```cl-transcript (:dynenv pax-std-env)
  (document "[see this][user-defined]

  [user-defined]: http://x.y" :format :html)
  .. <p><a href="http://x.y" >see this</a></p>
  ..
  ```
  ```
  (document "[see this][user-defined]" :format :html)
  .. WARNING:
  ..    Unresolvable reference link (:LABEL ("see" " " "this") :DEFINITION
  ..                                 ("user-defined"))
  ..
  .. [see this][user-defined]
  ..
  ```

  Use URLs with DEFINE-GLOSSARY-TERM as a better alternative to
  Markdown reference links (see @MARKDOWN-IN-DOCSTRINGS).""")


(defsection @unresolvable-reflinks (:title "Unresolvable Links")
  (unresolvable-reflink condition)
  (output-reflink restart)
  (output-label restart)
  (output-reflink function)
  (output-label function))

(define-condition unresolvable-reflink (warning condition-context-mixin)
  ((reflink :initarg :reflink :reader unresolvable-reflink-string)
   (locative :initarg :locative :reader unresolvable-reflink-locative))
  (:report print-unresolvable-reflink)
  (:documentation """When DOCUMENT encounters a @REFLINK that looks
  like a PAX construct but has no matching definition, it signals an
  [UNRESOLVABLE-REFLINK][condition] warning with the
  [OUTPUT-REFLINK][restart] and OUTPUT-LABEL restart available.

  If the warning is not handled, then it is printed to *ERROR-OUTPUT*,
  and it behaves as if [OUTPUT-LABEL][restart] was invoked."""))

(defun print-unresolvable-reflink (unresolvable-reflink stream)
  (let* ((c unresolvable-reflink)
         (reflink (unresolvable-reflink-string c))
         (locative #-cmucl (if (slot-boundp c 'locative)
                               (unresolvable-reflink-locative c)
                               nil)
                   #+cmucl (or (ignore-errors
                                (unresolvable-reflink-locative c))
                               'not-found)))
    (if locative
        (format stream "~@<No ~S found for ~S although ~S looks ~
                       like a ~S.~:@>"
                'dref reflink locative '@locative)
        (format stream "~@<No ~S found for ~S.~:@>" 'definitions reflink))))

(defun signal-unresolvable-reflink (reflink locative)
  (restart-case
      (let ((string (reflink-to-string reflink)))
        (warn 'unresolvable-reflink :reflink string :locative locative)
        (or (pt-get reflink :label) '("")))
    (output-label ()
      :report "Output only the label."
      (or (pt-get reflink :label) '("")))
    (output-reflink ()
      :report "Output the whole reflink."
      reflink)))

(define-restart output-reflink ()
  "In the context of an UNRESOLVABLE-REFLINK, print no warning, and leave
  the Markdown link unchanged. MUFFLE-WARNING is equivalent to
  OUTPUT-REFLINK.")

(defun output-reflink (&optional condition)
  "Invoke the OUTPUT-REFLINK restart."
  (declare (ignore condition))
  (invoke-restart 'output-reflink))

(define-restart output-label ()
  "In the context of an UNRESOLVABLE-REFLINK, print no warning, and
  replace the Markdown link by its label. For example,
  `[NONEXISTENT][function]` becomes `NONEXISTENT`.")

(defun output-label (&optional condition)
  "Invoke the OUTPUT-LABEL restart."
  (declare (ignore condition))
  (invoke-restart 'output-label))

(defun reflink-to-string (tree)
  (print-markdown (list tree) nil))


(defsection @autolink (:title "Autolink")
  "@MARKDOWN/INLINE-CODE automatically links to the corresponding
  definitions without having to use @REFLINKS. This works especially
  well in conjunction with @CODIFICATION. The following examples
  assume that *DOCUMENT-UPPERCASE-IS-CODE* is true. If that's not the
  case, explicit backticks are required on [WORD][@word] (but not on
  LOCATIVE)."
  (@specific-autolink section)
  (@unspecific-autolink section)
  (@escaping-autolinking section))

;;; This translator handles (:CODE "SOMETHING"), the parse of
;;; `SOMETHING`: looks for any references to "SOMETHING" and translates
;;; it to, for example, (:REFERENCE-LINK :LABEL ((:CODE "SOMETHING"))
;;; :DEFINITION ("function")) if there is a single function reference
;;; to it.
(defun autolink (parent tree word)
  (multiple-value-bind (targets foundp)
      (nth-value-or 1
        ;; This prefers a @SPECIFIC-AUTOLINK with a shorter name to an
        ;; @UNSPECIFIED-LOCATIVE with a longer one.
        (specific-autolink word parent tree)
        (unspecific-autolink word))
    (cond (foundp
           (dolist (target targets)
             (pushnew (dref-name (target-dref target)) *linked-names*
                      :test #'equal))
           (values (targets-to-tree `(,tree) nil targets)
                   nil t))
          (t
           tree))))


(defsection @specific-autolink (:title "Specific Autolink")
  """_Format:_ [WORD][@WORD] [LOCATIVE][LOCATIVE] or
  [LOCATIVE][LOCATIVE] [WORD][@WORD]

  The first @NAME in WORD (with depluralization) that forms a valid
  [DREF][class] with LOCATIVE is determined, and that definition is
  linked to. If no such name is found, then @UNSPECIFIC-AUTOLINK is
  attempted.

  _Examples:_

  - `\PRINT function` /RENDERS-AS PRINT function

  - `\type EQL` /RENDERS-AS type EQL

  - `\type EQL function` /RENDERS-AS type EQL function

  - ``DREF-NAME `(reader dref)` `` /RENDERS-AS DREF-NAME `(reader dref)`

      In this example LOCATIVE has spaces, so it needs to be marked up
      as code, too.""")

(defun specific-autolink (word parent tree)
  (when-let (xref (find-name (lambda (name)
                               (specific-autolink-dref parent tree name))
                             word :depluralize t))
    (cond ((eq (xref-locative-type xref) 'dislocated)
           (pushnew (xref-name xref) *linked-names* :test #'equal)
           (values () t))
          (t
           (values (dref-to-targets/specific xref) t)))))

(defun specific-autolink-dref (parent tree name)
  (loop for locative in (find-locatives-around parent tree name)
          thereis (specific-link-dref name locative)))

;;; Find locatives just before or after TREE in PARENT. For example,
;;; PARENT is (:PLAIN "See" "function" " " (:CODE "FOO")), and TREE is
;;; (:CODE "FOO").
(defun find-locatives-around (parent tree name)
  (let ((locatives ()))
    (labels ((try-string (string)
               (let ((locative (parse-locative-around string
                                                      :junk-allowed t
                                                      :name name)))
                 (when locative
                   (push locative locatives))))
             (try (element)
               (cond ((stringp element)
                      (try-string element))
                     ((eq :code (first element))
                      (try-string (second element))))))
      ;; Note that (EQ (THIRD REST) TREE) may be true multiple times,
      ;; for example if strings are interned and "FOO" occurs multiple
      ;; times in PARENT.
      (loop for rest on (rest parent)
            do (when (and (eq (third rest) tree)
                          (stringp (second rest))
                          (blankp (second rest)))
                 (try (first rest))
                 (return)))
      ;; For example, (:PLAIN "See" "the" "FOO" " " "function")
      (loop for rest on (rest parent)
            do (when (and (eq (first rest) tree)
                          (stringp (second rest))
                          (blankp (second rest)))
                 (try (third rest))
                 (return))))
    locatives))


(defsection @unspecific-autolink (:title "Unspecific Autolink")
  """_Format:_ [WORD][@WORD]

  The first @NAME in WORD (with depluralization, symbols only) that
  has some DEFINITIONS is determined, and those definitions are linked
  to. If no such name is found or the autolink to this name is
  _suppressed_ (see below), then WORD is left unchanged. If a locative
  is found before or after WORD, then @SPECIFIC-AUTOLINK is tried
  first.

  _Examples:_

  - `\PRINT` /RENDERS-AS PRINT

  - `\EQL` /RENDERS-AS EQL

  [suppressed-link-p function][docstring]""")

(defun unspecific-autolink (word)
  (when-let (drefs (find-name #'unspecific-link-definitions* word
                              :symbols-only t :depluralize t))
    (values (drefs-to-targets/unspecific (filter-suppressed-references drefs))
            t)))

(defun filter-suppressed-references (refs)
  (if (suppressed-link-p refs *linked-names*)
      ()
      refs))

(declaim (inline xref-name=))
(defun xref-name= (name ref)
  (equal name (xref-name ref)))

(defun suppressed-link-p (drefs linked-names)
  """@UNSPECIFIC-AUTOLINKing is suppressed if the name found has a
  @LOCAL-DEFINITION or was linked to before in the same docstring:

  - `My other CAR is also a CAR` /RENDERS-AS My other CAR is also a
    CAR

  - `[COS][] and COS` /RENDERS-AS [COS][] and COS

  - `[EQL][type] and EQL` /RENDERS-AS [EQL][type] and EQL

  - `EQ and the EQ function` /RENDERS-AS EQ and the EQ function

  @UNSPECIFIC-AUTOLINKing to T and NIL is also suppressed (see
  *DOCUMENT-LINK-TO-HYPERSPEC*):

  - `T and NIL` /RENDERS-AS T and NIL

  As an exception, a single link (be it either a @SPECIFIC-LINK or an
  unambiguous @UNSPECIFIC-LINK) to a SECTION, GLOSSARY-TERM or NOTE is
  not suppressed to allow their titles to be displayed or their
  docstring to be included properly:

  - `@NAME and @NAME` /RENDERS-AS @NAME and @NAME"""
  (and (loop for dref in drefs
             for name = (dref-name dref)
             do (when (or (member name '(t nil))
                          (has-local-definition-p name))
                  (return-from suppressed-link-p t))
             thereis (find name linked-names :test #'equal))
       (not (and drefs (null (cdr drefs))
                 (let ((dref (first drefs)))
                   (or (doctitle dref)
                       (typep dref 'note-dref)))))))


(defsection @escaping-autolinking (:title "Escaping Autolinking")
  """In the common case, when [*DOCUMENT-UPPERCASE-IS-CODE*][] is true,
  prefixing an uppercase @WORD with a backslash prevents it from being
  codified and thus also prevents @AUTOLINKing from kicking in. For
  example,

      \DOCUMENT

  renders as \DOCUMENT. If it should be marked up as code but not
  autolinked, the backslash must be within backticks like this:

      `\DOCUMENT`

  This renders as `\DOCUMENT`. Alternatively, the
  [DISLOCATED][locative] or the ARGUMENT locative may be used as in
  `[DOCUMENT][dislocated]`.""")

(defun maybe-unescape-or-autolink (parent tree)
  (when (parse-tree-p tree :code)
    (let ((string (second tree)))
      (if (starts-with #\\ string)
          `(:code ,(subseq string 1))
          (autolink parent tree string)))))


;;;; Common code for @LINKING

(declaim (inline %make-reflink))
(defun %make-reflink (label definition)
  `(:reference-link :label ,label :definition (,definition)))

;;; For LABEL (a parse tree fragment) and some references (in
;;; TARGETS), return a Markdown parse tree fragment to be spliced into
;;; a Markdown parse tree.
(defun targets-to-tree (label explicit-label-p targets)
  (if (endp targets)
      ;; All references were filtered out.
      label
      (let* ((target-1 (first targets))
             (ref-1 (target-dref target-1))
             (ambiguousp (cdr targets)))
        ;; Pick off the special cases
        (when (not ambiguousp)
          (cond ((local-definition-p ref-1)
                 (return-from targets-to-tree label))
                ((typep ref-1 'note-dref)
                 (return-from targets-to-tree
                   (or (codify-and-link-tree (translate-dref-docstring ref-1))
                       ;; Returning NIL would look like we didn't succeed.
                       '(""))))
                ((typep ref-1 'concept-dref)
                 (maybe-index target-1)
                 (return-from targets-to-tree
                   ;; We ignore EXPLICIT-LABEL-P
                   (or (document-definition-title ref-1 :format nil)
                       '(""))))))
        (normal-targets-to-tree
         label explicit-label-p
         (join-ambiguous-clhs-targets
          (%filter-and-maybe-index-special-targets targets))))))

;;; Instead of linking to individual CLHS pages with the same name,
;;; link to the disambiguation page.
(defun join-ambiguous-clhs-targets (targets)
  (labels ((%dref-name (dref)
             ;; KLUDGE: This is currently the only case in
             ;; *HYPERSPEC-DEFINITIONS* where a GO locative (already
             ;; resolved) screws up equivalence by name.
             (let ((name (dref-name dref)))
               (if (and (equal name "Lambda Symbol")
                        (equal (dref-locative dref) '(clhs section)))
                   'lambda
                   name)))
           (disambiguation-target (dref)
             ;; This may be NIL for CLASS-NAME, which has defintions
             ;; as GENERIC-FUNCTION and SETF-GENERIC-FUNCTION, but no
             ;; disambiguation page in the CLHS because the name there
             ;; is (SETF CLASS-NAME) for one of them.
             (find-target (make-instance 'clhs-dref
                                         :name (%dref-name dref)
                                         :locative '(clhs nil)))))
    (let ((maybe-to-replace ())
          (to-replace ())
          (to-remove ()))
      (dolist (target targets)
        (let ((dref (target-dref target)))
          (when (and (typep dref 'clhs-dref)
                     (disambiguation-target dref))
            (let* ((name (%dref-name dref))
                   (clhs-dref (find name maybe-to-replace :key #'%dref-name)))
              (cond (clhs-dref
                     (pushnew clhs-dref to-replace)
                     (push dref to-remove))
                    (t
                     (push dref maybe-to-replace)))))))
      (if to-replace
          (let ((new-targets ()))
            (dolist (target targets)
              (let ((dref (target-dref target)))
                (unless (member dref to-remove)
                  (push (if (member dref to-replace)
                            (or (disambiguation-target dref)
                                (assert nil))
                            target)
                        new-targets))))
            (reverse new-targets))
          targets))))

(defun %filter-and-maybe-index-special-targets (targets)
  (loop for target in targets
        ;; Because local references suppress linking in
        ;; @UNSPECIFIC-AUTOLINK and in the @UNSPECIFIC-LINK case they
        ;; are filtered out (because FIND-TARGET returns NIL in
        ;; DREFS-TO-TARGETS), these can come only from
        ;; @SPECIFIC-LINKs, which are always unambiguous (there is at
        ;; most one TARGET for the reflink).
        do (assert (not (local-definition-p (target-dref target))))
        unless (typep (target-dref target) 'note-dref)
          do (maybe-index target)
        unless (typep (target-dref target) '(or concept-dref note-dref))
          ;; Because CONCEPTs and NOTEs live in the VARIABLE
          ;; namespace, we leave at least one unfiltered (we rely on
          ;; TARGETS-TO-TREE having handled the single CONCEPT and
          ;; single NOTE cases.
          collect target))

;;; TARGETS have global definitions that can be linked to. All the
;;; special cases have been handled already.
(defun normal-targets-to-tree (label explicit-label-p targets)
  (let* ((target-1 (first targets))
         (ref-1 (target-dref target-1))
         (ambiguousp (cdr targets)))
    (cond ((not ambiguousp)
           (let ((label (or (and (not explicit-label-p)
                                 (document-definition-title
                                  ref-1 :format nil))
                            label)))
             (cond ((fake-pax-target-p target-1)
                    label)
                   (t
                    `(,(%make-reflink label (link-to-target target-1)))))))
          ((eq *subformat* :plain)
           label)
          ((livep)
           ;; [`label`](pax:name)
           `((:explicit-link
              :label ,label
              :source ,(finalize-pax-url
                        (name-to-pax-url (dref-name ref-1))))))
          (t
           ;; `label`([0][link-id-1] [1][link-id-2])
           `(,@label
             "("
             ,@(loop
                 for i upfrom 0
                 for target in (sort-references targets :key #'target-dref)
                 append `(,@(unless (zerop i)
                              '(" "))
                          ,(%make-reflink `(,(code-fragment i))
                                          (link-to-target target))))
             ")")))))


(defsection @linking-to-the-hyperspec (:title "Linking to the HyperSpec")
  (*document-link-to-hyperspec* variable)
  (*document-hyperspec-root* variable))

(defvar/auto *document-link-to-hyperspec* t
  """If true, consider definitions found in the Common Lisp HyperSpec
  for linking. Consider the following rendering example:

  - `\\PRINT` /RENDERS-AS PRINT

  In offline documentation, this is a link to the HyperSpec unless
  `#'PRINT` in the running Lisp is @DOCUMENTABLE, in which case a link
  is made to that definition (according to @UNSPECIFIC-LINK
  filtering).

  When @BROWSING-LIVE-DOCUMENTATION, everything is @LINKABLE (unless
  restricted by *BROWSE-CONTEXT*), so the generated link will go to a
  disambiguation page that lists the definition in the Lisp and in the
  HyperSpec.

  Locatives work as expected (see *DOCUMENT-LINK-CODE*): `\FIND-IF`
  links to FIND-IF, `\FUNCTION` links to FUNCTION, and
  `[FUNCTION][type]` links to [FUNCTION][type].

  @UNSPECIFIC-AUTOLINKing to T and NIL is suppressed. If desired, use
  @REFLINKs such as `[T][]` (/RENDERS-AS [T][]) or
  `[T][constant]` (/RENDERS-AS [T][constant]).

  Note that linking explicitly with the CLHS locative is not subject
  to the value of this variable, so the following renderings are
  unchanged even if *DOCUMENT-LINK-TO-HYPERSPEC* is NIL:

  - `[PRINT][clhs]` /RENDERS-AS [PRINT][clhs]

  - `PRINT clhs` /RENDERS-AS  PRINT clhs

  See also the filtering of @UNSPECIFIC-LINKs.""")

(defun maybe-filter-clhs-drefs (drefs)
  (let ((clhs-drefs-for-stuff-being-documented
          (loop for dref in drefs
                when (clhs-dref (dref-name dref) (dref-locative dref))
                  collect it)))
    (remove-if
     (lambda (dref)
       (and (typep dref 'clhs-dref)
            (or (note /filter-clhs-for-stuff-being-documented
                  "Links to the CLHS are filtered out when the
                  corresponding non-CLHS definition is being
                  documented (and thus among the links)."
                  (find dref clhs-drefs-for-stuff-being-documented
                        :test #'xref=))
                (and (not *document-link-to-hyperspec*)
                     (not (clhs-dref-explicit-p dref))))))
     drefs)))

(defun print-also-see (dref stream)
  (when (and (not *first-pass*) *document-link-to-hyperspec*
             (not (livep)))
    (when-let ((clhs-dref (clhs-dref (dref-name dref)
                                     (dref-locative dref))))
      (document-docstring
       (format nil "Also, see the [\\CLHS][~A ~A]."
               (prin1-to-markdown (dref-name clhs-dref))
               (prin1-to-markdown (dref-locative clhs-dref)))
       stream))))

(defvar/auto *document-hyperspec-root*
  "http://www.lispworks.com/documentation/HyperSpec/"
  """The \URL to the Common Lisp HyperSpec or the Metaspec where
  *DOCUMENT-LINK-TO-HYPERSPEC* and explicit [CLHS][locative] links go.
  The \URL may not have a scheme, in which case `file` is assumed.

  In its full form, this is either `(:HYPERSPEC <URL>)` or `(:METASPEC
  <URL>)`. If a string, then :HYPERSPEC is assumed.

  To use the Metaspec, set this to e.g. `(:METASPEC "https://metaspec.dev/")`.

  The default value is the canonical location. When [invoked from
  Emacs][ @browsing-live-documentation], the Elisp variable
  `mgl-pax-hyperspec-root` is in effect.""")

(defun find-clhs-url (dref)
  (when (eq (dref-locative-type dref) 'clhs)
    (let* ((name (dref-name dref))
           (locative (dref-locative-args dref))
           (locative-type (locative-type locative)))
      ;; This parallels DREF* (METHOD (T (EQL CLHS) T)).
      (cond ((eq locative-type 'glossary-term)
             (find-hyperspec-glossary-entry-url name
                                                *document-hyperspec-root*))
            ((eq locative-type 'section)
             (or (find-hyperspec-issue-url name *document-hyperspec-root*)
                 (find-hyperspec-section-url name
                                             *document-hyperspec-root*)))
            (t
             (find-hyperspec-definition-url name locative
                                            *document-hyperspec-root*))))))

;;; Just for the generated docstrings. See CLHS locative.
(defvar *format-directive-alias-links* nil
  #.(with-output-to-string (out)
      (loop for alias in *hyperspec-format-directive-aliases*
            for i upfrom 0
            do (unless (zerop i)
                 (if (zerop (mod i 4))
                     (format out "~%")
                     (format out " ")))
               (format out "[~A][~A clhs]"
                       (escape-markdown alias)
                       (escape-markdown (prin1-to-string alias))))))
(defvar *reader-macro-alias-links* nil
  #.(with-output-to-string (out)
      (loop for alias in *hyperspec-reader-macro-char-aliases*
            for i upfrom 0
            do (unless (zerop i)
                 (if (zerop (mod i 4))
                     (format out "~%")
                     (format out " ")))
               (format out "[~A][~A clhs]"
                       (escape-markdown alias)
                       (escape-markdown (prin1-to-string alias))))))


;;;; External references: beginnings of an abstraction for DREFs
;;;; denoting stuff that lives outside the running image (e.g. CLHS
;;;; and GLOSSARY-TERMs with URLs). This could serve the needs of e.g.
;;;; linking to the MOP.

(defun external-dref-url (dref)
  (or (when (typep dref 'clhs-dref)
        (find-clhs-url dref))
      (when (typep dref 'glossary-term-dref)
        (when-let (glossary-term (resolve dref nil))
          (glossary-term-url glossary-term)))
      (when (typep dref 'url-dref)
        (first (dref-locative-args dref)))))

(defun external-dref-p (dref)
  (external-dref-url dref))


(defsection @linking-to-sections (:title "Linking to Sections")
  "The following variables control how to generate section numbering,
  table of contents and navigation links."
  (*document-link-sections* variable)
  (*document-max-numbering-level* variable)
  (*document-max-table-of-contents-level* variable)
  (*document-text-navigation* variable)
  (*document-fancy-html-navigation* variable))

(defvar/auto *document-link-sections* t
  "When true, HTML anchors and PDF destinations are generated before
  the headings (e.g. of sections), which allows the table of contents
  to contain links and also code-like references to sections (like
  `@FOO-MANUAL`) to be translated to links with the SECTION-TITLE
  being the link text.")

(defvar/auto *document-max-numbering-level* 3
  "A non-negative integer. In their hierarchy, sections on levels less
  than this value get numbered in the format of `3.1.2`. Setting it to
  0 turns numbering off.")

(defvar/auto *document-max-table-of-contents-level* 3
  "An integer that determines the depth of the table of contents.

  - If negative, then no table of contents is generated.

  - If non-negative and there are multiple top-level sections on a
    page, then they are listed at the top of the page.

  - If positive, then for each top-level section a table of contents
    is printed after its heading, which includes a nested tree of
    section titles whose depth is limited by this value.

  If *DOCUMENT-LINK-SECTIONS* is true, then the tables will link to
  the sections.")

(defvar/auto *document-text-navigation* nil
  "If true, then before each heading a line is printed with links to
  the previous, parent and next section. Needs
  *DOCUMENT-LINK-SECTIONS* to be on to work.")

(defvar/auto *document-fancy-html-navigation* t
  "If true and the output format is HTML, then headings get a
  navigation component that consists of links to the previous, parent,
  next section, a self-link, and a link to the definition in the
  source code if available (see :SOURCE-URI-FN in DOCUMENT). This
  component is normally hidden, it is visible only when the mouse is
  over the heading. Has no effect if *DOCUMENT-LINK-SECTIONS* is
  false.")

(defun print-toplevel-section-lists (pages)
  (when (<= 0 *document-max-table-of-contents-level*)
    (dolist (page pages)
      (when (page-written-in-first-pass-p page)
        (print-toplevel-section-list page)))))

(defun print-toplevel-section-list (page)
  (let ((toplevel-headings (toplevel-headings-on-page page)))
    (when (< 1 (length toplevel-headings))
      (with-temp-output-to-page (stream page)
        (dolist (heading toplevel-headings)
          (print-table-of-contents-entry heading stream))
        (%ensure-md-paragraph stream)))))

(defun toplevel-headings-on-page (page)
  (loop for heading across *headings*
        when (and (zerop (heading-level heading))
                  (find (heading-object heading) (page-definitions page)
                        :test #'xref=))
          collect heading))

(defun print-table-of-contents (dref stream)
  (when (zerop *heading-level*)
    (let ((pos (heading-position dref *heading-level*))
          (toc-title-printed nil))
      (flet ((ensure-toc-title ()
               (unless toc-title-printed
                 (heading (+ *heading-level* 1 *heading-offset*) stream)
                 (format stream " Table of Contents~%~%")
                 (setq toc-title-printed t))))
        (loop for i upfrom (1+ pos) below (length *headings*)
              for heading = (aref *headings* i)
              while (plusp (heading-level heading))
              do (when (<= (heading-level heading)
                           *document-max-table-of-contents-level*)
                   (ensure-toc-title)
                   (print-table-of-contents-entry heading stream))))
      (when toc-title-printed
        (%ensure-md-paragraph stream)))))

(defun heading-position (dref heading-level)
  ;; DREF may be DOCUMENTed multiple times at different depths. See
  ;; MGL-PAX-TEST::TEST-TABLE-OF-CONTENTS-REAPATED-SECTION-DEPTH.
  (position-if (lambda (heading)
                 (and (xref= (heading-object heading) dref)
                      (= (heading-level heading) heading-level)))
               *headings*))

(defun print-table-of-contents-entry (heading stream)
  (let ((dref (heading-object heading))
        (title (heading-title heading))
        (level (heading-level heading))
        (number (heading-number heading)))
    (let ((target-id (link-to-definition dref)))
      (write-markdown-pt
       `((:bullet-list
          (:list-item
           (:plain
            ,@(if (and *document-link-sections* target-id)
                  `((:reference-link
                     :label (,(format-heading-number number) ,@title)
                     :definition (,target-id)))
                  `(,(format-heading-number number) ,title))))))
       t (max 0 (1- level)) stream))))

(defun print-section-title (stream dref title-pt link-title-to)
  (when *document-link-sections*
    (unless (eq *format* :pdf)
      (anchor dref stream))
    (navigation-link dref stream)
    (fancy-navigation dref stream))
  (write-markdown-pt `((:heading
                        :level ,(+ 1 *heading-level* *heading-offset*)
                        :contents ,(section-title-link-pt dref title-pt
                                                          link-title-to)))
                     t 0 stream)
  (when (and *document-link-sections* (eq *format* :pdf))
    (anchor dref stream)))

(defun section-title-link-pt (dref title-pt link-title-to)
  "When @GENERATING-DOCUMENTATION in [HTML][@HTML-OUTPUT], WITH-HEADING
  will link the title to LINK-TITLE-TO (a DREF) or /M-- if that's NIL
  /M-- to its own anchor. If LINK-TITLE-TO is not a definition
  currently documented, the resulting link will be broken."
  (cond ((not (and *document-link-sections*
                   (eq *format* :html)))
         title-pt)
        (link-title-to
         ;; Hovering over the section title will show the title of
         ;; LINK-TITLE-TO from the Markdown reference link definition.
         `((:reference-link :label ,(cons (format-heading-number) title-pt)
            :definition (,(link-to-definition link-title-to)))))
        ((in-context-only-p dref)
         title-pt)
        (t
         `((:raw-html ,(format nil "<a href=~S>"
                               (if (livep)
                                   (finalize-pax-url (dref-to-pax-url dref))
                                   (object-uri dref))))
           ,@title-pt
           (:raw-html "</a>")))))

(defun fancy-navigation-p ()
  (and *document-fancy-html-navigation*
       *document-link-sections*
       (eq *format* :html)))

(defun fancy-navigation (dref stream)
  (when (fancy-navigation-p)
    (when-let ((position (position dref *headings* :key #'heading-object
                                   :test #'xref=)))
      (let* ((level (heading-level (aref *headings* position)))
             (n (length *headings*))
             (prev (when (and (plusp position)
                              (plusp level))
                     (aref *headings* (1- position))))
             (up (when (plusp level)
                   (find (1- level) (subseq *headings* 0 position)
                         :from-end t :key #'heading-level)))
             (next (when (< position (1- n))
                     (let ((next (aref *headings* (1+ position))))
                       ;; Prev and next stay within the same top-level
                       ;; section.
                       (unless (zerop (heading-level next))
                         next))))
             (source-uri (when (not (in-context-only-p dref))
                           (source-uri dref))))
        (write-markdown-pt
         `((:plain
            (:raw-html "<span class=\"outer-navigation\">")
            (:raw-html "<span class=\"navigation\">")
            ,@(when prev
                `((:reference-link :label ((:entity "&#8592;"))
                   :definition (,(link-to-definition
                                  (heading-object prev))))))
            ,@(when up
                `(" " (:reference-link :label ((:entity "&#8593;"))
                       :definition (,(link-to-definition
                                      (heading-object up))))))
            ,@(when next
                `(" " (:reference-link :label ((:entity "&#8594;"))
                       :definition (,(link-to-definition
                                      (heading-object next))))))
            " "
            (:reference-link :label ((:entity "&#8634;"))
             :definition (,(link-to-definition dref)))
            ,@(when source-uri
                `(" " (:raw-html ,(format nil "<a href=~S title=~S>&#955;</a>"
                                   source-uri
                                   (if (browsingp)
                                       "Edit in Emacs"
                                       "View definition")))))
            (:raw-html "</span>")
            (:raw-html "</span>")))
         t 0 stream)))))

(defun write-navigation-link (heading stream)
  (let ((target-id (link-to-definition (heading-object heading)))
        (title (print-markdown (heading-title heading) nil)))
    (format stream "[~A][~A]" title target-id)))

(defun navigation-link (dref stream)
  (when (and *document-link-sections* *document-text-navigation*)
    (let* ((position (position dref *headings* :key #'heading-object
                               :test #'xref=))
           (level (heading-level (aref *headings* position)))
           (n (length *headings*))
           (writtenp nil))
      (when (< position (1- n))
        (format stream "Next: ")
        (write-navigation-link (aref *headings* (1+ position)) stream)
        (setq writtenp t))
      (when (plusp position)
        (when writtenp
          (format stream " "))
        (format stream "Prev: ")
        (write-navigation-link (aref *headings* (1- position)) stream)
        (setq writtenp t))
      (when (plusp level)
        (when writtenp
          (format stream " "))
        (let ((parent (find (1- level) (subseq *headings* 0 position)
                            :from-end t :key #'heading-level)))
          (format stream "Up: ")
          (write-navigation-link parent stream))
        (setq writtenp t))
      (when writtenp
        (format stream "~%~%")))))

(defun format-heading-number (&optional (heading-number *heading-number*))
  (format nil "~@[~{~D~^.~} ~]"
          (when (and (<= (length heading-number)
                         *document-max-numbering-level*)
                     (numbered-heading-number-p heading-number))
            heading-number)))


(defsection @local-definition (:title "Local Definition")
  """While documentation is generated for a definition, that
  definition is considered local. Other local definitions may also be
  established. Local definitions inform @CODIFICATION through
  @INTERESTING @NAMEs and affect @UNSPECIFIC-AUTOLINKing.

  ```
  (defun foo (x)
    "FOO adds one to X."
    (1+ x)
  ```

  In this example, while the docstring of FOO is being processed, the
  global definition `(DREF 'FOO 'FUNCTION)` is also considered local,
  which suppresses linking FOO in FOO's docstring back to its
  definition. If FOO has other definitions, @UNSPECIFIC-AUTOLINKing to
  those is also suppressed.

  Furthermore, the purely local definition `(DREF 'X 'ARGUMENT)` is
  established, causing the argument name `X` to be
  [codified][@codification] because `X` is now @INTERESTING.

  See DOCUMENTING-DEFINITION and WITH-DISLOCATED-NAMES in
  @EXTENDING-DOCUMENT.""")

;;; A list of references with special rules for linking. The
;;; definition being documented is always on this list (see
;;; DOCUMENTING-DEFINITION). Arguments of functions and similar
;;; typically also are. Bound by WITH-LOCAL-DEFINITIONS.
(defvar *local-definitions*)

(defun has-local-definition-p (name)
  (find name *local-definitions* :test #'xref-name=))

(defun local-definition-p (dref)
  (find dref *local-definitions*))


(defsection @link-format (:title "Link Format")
  """The following variables control various aspects of links and \URLs."""
  (*document-url-versions* variable)
  (*document-min-link-hash-length* variable)
  (*document-base-url* variable))

(defvar/auto *document-url-versions* '(2 1)
  """A list of versions of PAX \URL formats to support in the
  generated documentation. The first in the list is used to generate
  links.

  PAX emits HTML anchors before the documentation of SECTIONs
  (see @LINKING-TO-SECTIONS) and other things (see @LINKING). For the
  function `FOO`, in the current version (version 2), the anchor is
  `<a id="MGL-PAX:FOO%20FUNCTION">`, and its \URL will end
  with `\\#MGL-PAX:FOO%20FUNCTION`.

  > /NOTE To make the \URL independent of whether a symbol is
  > [internal or external][find-symbol] to their SYMBOL-PACKAGE,
  > single colon is printed where a double colon would be expected.
  > Package and symbol names are both printed verbatim except for
  > escaping colons and spaces with a backslash. For exported symbols
  > with no funny characters, this coincides with how PRIN1 would
  > print the symbol, while having the benefit of making the \URL
  > independent of the Lisp printer's escaping strategy and producing
  > human-readable output for mixed-case symbols. No such promises are
  > made for non-ASCII characters, and their \URLs may change in
  > future versions. Locatives are printed with PRIN1.

  Version 1 is based on the more strict HTML4 standard and the id of
  `FOO` is `"x-28MGL-PAX-3A-3AFOO-20FUNCTION-29"`. This is supported
  by GitHub-flavoured Markdown. Version 2 has minimal clutter and is
  obviously preferred. However, in order not to break external links,
  by default, both anchors are generated.

  Let's understand the generated Markdown.

  ```
  (defun foo (x))

  (document #'foo :format :markdown)
  => ("<a id=\"x-28MGL-PAX-3AFOO-20FUNCTION-29\"></a>
  <a id=\"MGL-PAX:FOO%20FUNCTION\"></a>

  - [function] **FOO** *X*
  ")

  (let ((*document-url-versions* '(1)))
    (document #'foo :format :markdown))
  => ("<a id=\"x-28MGL-PAX-3AFOO-20FUNCTION-29\"></a>

  - [function] **FOO** *X*
  ")
  ```""")

(defun anchor (dref stream)
  (cond ((eq *subformat* :plain))
        ((not (eq *format* :pdf))
         (let ((v1 (member 1 *document-url-versions*))
               (v2 (member 2 *document-url-versions*)))
           (when (or v1 v2)
             (write-markdown-pt
              `((:paragraph
                 ,@(when v1
                     `((:raw-html ,(format nil "<a id=~S>"
                                           (html4-safe-name
                                            (dref-to-anchor-v1 dref))))
                       (:raw-html "</a>")))
                 ,@(when v2
                     `(,@(when v1
                           `(,(format nil "~%")))
                       (:raw-html ,(format nil "<a id=~S>"
                                           (urlencode
                                            (dref-to-anchor dref))))
                       (:raw-html "</a>")))))
              t 0 stream))))
        ;; :PDF works only with URL v1. Since PDF destinations are not
        ;; really usable reliably anyway when opening the PDF, we
        ;; don't care what *DOCUMENT-URL-VERSIONS* says.
        (t
         (write-markdown-pt
          `((:plain
             ,@(inline-pandoc-latex
                (unless (typep dref 'section-dref)
                  "\\phantomsection")
                "\\label{"
                (html4-safe-name (dref-to-anchor-v1 dref))
                "}")))
          nil 0 stream))))

(defun anchor-id (dref)
  (if (= (first *document-url-versions*) 1)
      (html4-safe-name (dref-to-anchor-v1 dref))
      (urlencode (dref-to-anchor dref))))

;;; Return the unescaped name of the HTML anchor for DREF. See
;;; URLENCODE.
(defgeneric dref-to-anchor (dref)
  (:method (dref)
    (with-standard-io-syntax*
      ;; The locative may not be readable (e.g. methods with EQL
      ;; specializers with unreadable stuff).
      (let ((*print-readably* nil))
        (format nil "~A ~S" (dref-url-name dref)
                (dref-document-locative dref))))))

(defgeneric dref-to-anchor-v1 (dref)
  (:method (dref)
    (with-standard-io-syntax*
      (let ((*print-readably* nil))
        (format nil "(~A ~S)" (dref-url-name dref)
                (dref-document-locative dref))))))

(defun dref-to-pax-url (dref)
  (urlencode
   (with-standard-io-syntax*
     (let ((*print-readably* nil))
       (format nil "pax:~A ~S" (dref-url-name dref)
               (dref-document-locative dref))))))

(defun dref-url-name (dref)
  (if (dref-document-princ-name-p dref)
      (princ-to-string (dref-name dref))
      (prin1-funny-to-string (dref-name dref))))

(defun name-to-pax-url (name)
  (urlencode
   (with-standard-io-syntax*
     (format nil "pax:~A" (prin1-funny-to-string name)))))

;;; This is kind of the collective inverse of DREF-TO-PAX-URL and
;;; NAME-TO-PAX-URL. PATH must be URLDECODEd.
(defun definitions-for-pax-url-path (path)
  (with-standard-io-syntax*
    (let ((*print-readably* nil))
      (with-input-from-string (stream path)
        (let ((name (handler-case
                        (read-funny stream nil)
                      (error (e)
                        (error "~@<Bad ~S in PAX URL path ~S.~%~A~:@>"
                               'dref::@name path e)))))
          (let ((drefs (definitions* name))
                (locative-string (trim-whitespace
                                  (read-stream-content-into-string stream))))
            (cond ((zerop (length locative-string))
                   drefs)
                  (t
                   ;; Don't try to READ the locative args because they
                   ;; may be unreadable. Just validate the locative
                   ;; type.
                   (unless (validate-parsed-locative-type locative-string)
                     (error "~@<Bad ~S in PAX URL path ~S~:@>"
                            'dref::@locative-type path))
                   (ensure-list
                    ;; Since PATH was generated by DREF-TO-PAX-URL, we
                    ;; can simply require an exact match. This relies
                    ;; on @STABLE-PRINTED-LOCATIVES. Conveniently,
                    ;; DREF-TO-PAX-URL on a DOCOVER is the same as on
                    ;; its REDIRECT.
                    (let ((urlencoded-path (format nil "pax:~A"
                                                   (urlencode path))))
                      (find urlencoded-path drefs :key #'dref-to-pax-url
                            :test #'string=)))))))))))


(defvar/auto *document-min-link-hash-length* 4
  "Recall that @MARKDOWN/REFLINKs (like `[label][id]`) are used for
  @LINKING. It is desirable to have ids that are short to maintain
  legibility of the generated Markdown, but also stable to reduce the
  spurious diffs in the generated documentation, which can be a pain
  in a version control system.

  Clearly, there is a tradeoff here. This variable controls how many
  characters of the MD5 sum of the full link id (the reference as a
  string) are retained. If collisions are found due to the low number
  of characters, then the length of the hash of the colliding
  reference is increased.

  This variable has no effect on the HTML generated from Markdown, but
  it can make Markdown output more readable.")

(defun hash-target-anchor (string detect-collision-fn
                           &key (min-n-chars *document-min-link-hash-length*))
  (let ((hex (byte-array-to-hex-string (md5:md5sum-string string))))
    (loop for len upfrom min-n-chars upto 32
          do (let ((hash (subseq hex 0 (min 32 len))))
               (unless (funcall detect-collision-fn hash)
                 (return-from hash-target-anchor hash))))
    (assert nil () "MD5 collision detected.")))

(defun byte-array-to-hex-string (byte-array)
  (declare (type (vector (unsigned-byte 8)) byte-array))
  (let* ((n (length byte-array))
         (s (make-string (* 2 n) :element-type 'base-char))
         (hex-digits "0123456789abcdef"))
    (dotimes (i n)
      (let ((byte (aref byte-array i)))
        (multiple-value-bind (div rem) (floor byte 16)
          (setf (aref s (* 2 i)) (aref hex-digits div))
          (setf (aref s (1+ (* 2 i))) (aref hex-digits rem)))))
    s))


(defvar/auto *document-mark-up-signatures* t
  "When true, some things such as function names and arglists are
  rendered as bold and italic. In @HTML-OUTPUT and @PDF-OUTPUT,
  locative types become links to sources (if :SOURCE-URI-FN is
  provided, see @PAGES), and the symbol becomes a self-link for your
  permalinking pleasure.

  For example, a reference is rendered in Markdown roughly as

      - [function] foo x y

  With this option on, the above becomes

      - [function] **foo** *x y*

  Also, in HTML `**foo**` will be a link to that very entry and
  `[function]` may turn into a link to sources.")

(defun mark-up-signatures-with-links-p ()
  (and *document-mark-up-signatures*
       ;; KLUDGE: GitHub has trouble displaying things like
       ;; '`*package*`, so disable this Markdown.
       (member *format* '(:html :pdf))))

;;; PRINT DREF to STREAM as
;;;
;;;     - [locative-type] name
;;;
;;; When generating HTML, link NAME to the anchor of DREF.
(defun/auto print-dref-bullet (dref stream)
  (let ((label-pt (dref-bullet-label dref))
        (locative-type (string-downcase
                        (locative-type (dref-document-locative dref)))))
    (write-markdown-pt
     `((:bullet-list
        (:list-item
         ,(if (not *document-mark-up-signatures*)
              `(:plain "[" ,locative-type "] " ,@label-pt)
              (ecase *format*
                ((:html)
                 (let ((source-uri (source-uri dref)))
                   `(:plain
                     ,@(unless (eq *subformat* :w3m)
                         `((:raw-html "<span class=dref-bullet>")
                           (:raw-html "<span class=dref>")
                           (:raw-html "<span class=\"locative-type\">")
                           ,@(when source-uri
                               `((:raw-html
                                  ,(format nil "<a href=~S title=~S>"
                                           source-uri
                                           (if (browsingp)
                                               "Edit in Emacs"
                                               "View definition")))))))
                     (:plain ,(format nil "[~A]" locative-type))
                     ,@(unless (eq *subformat* :w3m)
                         `(,@(when source-uri
                               '((:raw-html "</a>")))
                           (:raw-html "</span> ")
                           (:raw-html "<span class=\"dref-name\">")))
                     " "
                     (:explicit-link :label ,label-pt
                      :source ,(if (livep)
                                   ;; Link to a separate pax: page.
                                   (finalize-pax-url (dref-to-pax-url dref))
                                   ;; Link to self within the page.
                                   (format nil "#~A"
                                           (urlencode (dref-to-anchor dref)))))
                     ,@(unless (eq *subformat* :w3m)
                         '((:raw-html "</span>")
                           (:raw-html "</span>"))))))
                ((:pdf)
                 (let ((source-uri (source-uri dref)))
                   `(:plain
                     ,@(if source-uri
                           (inline-pandoc-latex
                            "\\paxlocativetypewithsource{"
                            (escape-tex source-uri)
                            "}{"
                            (escape-tex locative-type)
                            "}")
                           (inline-pandoc-latex
                            "\\paxlocativetype{"
                            (escape-tex locative-type)
                            "}"))
                     ,@(inline-pandoc-latex
                        "\\paxname{"
                        (escape-tex
                         (trim-whitespace
                          (print-markdown label-pt nil :format :plain)))
                        "}"))))
                ((:markdown)
                 `(:plain ,(format nil "[~A] " locative-type)
                   (:strong ,@label-pt)))
                ((nil)))))))
     nil 0 stream)))

(defun dref-bullet-label (dref)
  (let ((title (doctitle dref)))
    (if title
        (document-title title :dref dref
                        ;; Emphasis is set in the context.
                        :deemph t :format nil)
        (list (if (dref-document-princ-name-p dref)
                  (princ-to-string* (dref-name dref))
                  (prin1-to-string* (dref-name dref)))))))

(defun print-end-bullet (stream)
  (when (and (eq *format* :html)
             (not (eq *subformat* :w3m)))
    ;; End the "dref-bullet" span left open by PRINT-DREF-BULLET
    (write-markdown-pt '((:plain (:raw-html "</span>"))) nil 0 stream))
  (%ensure-md-paragraph stream))

(defun source-uri (reference)
  (let ((fn (page-source-uri-fn *page*)))
    (if fn
        (funcall fn reference)
        nil)))

(defun print-arglist (arglist stream)
  (let* ((tree (if (stringp arglist)
                   (parse-markdown arglist)
                   (arglist-to-tree arglist))))
    (write-markdown-pt
     (cond ((not *document-mark-up-signatures*)
            tree)
           ((and (eq *format* :html)
                 (not (eq *subformat* :w3m)))
            `((:plain
               (:raw-html "<span class=\"arglist\">")
               ,@tree
               (:raw-html "</span>"))))
           (t
            `((:plain (:emph ,@tree)))))
     nil 0 stream)))

;;; Print a lambda list of any kind (ordinary, macro, etc) or a method
;;; arglist to a string. Arg names are printed without the package
;;; prefix, default values with the package prefix. For specializers
;;; in method arglists to be distinguishable from nested macro lambda
;;; lists, they look like
;;;
;;; (:method (x string) y (z (eql 7)) ...)
;;;
;;; else the specializers are printed without package information.
(defun arglist-to-tree (arglist)
  (multiple-value-bind (methodp arglist)
      (if (eq (first arglist) :method)
          (values t (rest arglist))
          (values nil arglist))
    ;; The pretty printing settings do not apply to the arglist as a
    ;; single object but to its parts printed individually.
    (let ((*print-pretty* t)
          (*print-right-margin* 80)
          (children ()))
      (labels
          ((add (&rest args)
             (dolist (arg args)
               (push arg children)))
           (resolve* (object)
             (if (mark-up-signatures-with-links-p)
                 (apply #'add (arglist-object-to-md-trees object))
                 (add (prin1-to-string* object))))
           (add-arg (arg level)
             (declare (special *nesting-possible-p*))
             (cond ((member arg '(&key &optional &rest &body))
                    (when (member arg '(&key &optional))
                      (setq *nesting-possible-p* nil))
                    (add (prin1-to-string* arg)))
                   ((symbolp arg)
                    (add (maybe-downcase-all-uppercase-code
                          (if (keywordp arg)
                              (prin1-to-string arg)
                              (symbol-name arg)))))
                   ((atom arg)
                    (add (prin1-to-string* arg)))
                   (*nesting-possible-p*
                    (add-arglist arg (1+ level)))
                   ;; &KEY or &OPTIONAL default values
                   ((<= (length arg) 3)
                    (let ((print-name
                            (maybe-downcase-all-uppercase-code
                             (symbol-name
                              (if (consp (first arg))
                                  ;; Find :X in ((:X *X*) 7).
                                  (caar arg)
                                  (first arg))))))
                      (cond ((second arg)
                             ;; (X 7 XP) or (X 7) renders as (X 7)
                             (add "(" print-name " ")
                             (resolve* (second arg))
                             (add ")"))
                            (t
                             ;; (X NIL XP), (X NIL), (X) renders as X
                             (add print-name)))))
                   (t
                    (add (prin1-to-string* arg)))))
           (add-arglist (arglist level)
             (let ((*nesting-possible-p* (not methodp)))
               (declare (special *nesting-possible-p*))
               (unless (= level 0)
                 (add "("))
               (loop for i upfrom 0
                     for rest on arglist
                     do (when (eq (first rest) '&aux)
                          (return))
                        (unless (zerop i)
                          (add " "))
                        (add-arg (car rest) level)
                        ;; Handle (&WHOLE FORM NAME . ARGS) and similar.
                        (unless (listp (cdr rest))
                          (add " . ")
                          (add-arg (cdr rest) level)))
               (unless (= level 0)
                 (add ")")))))
        (add-arglist arglist 0)
        `((:plain ,@(nreverse children)))))))

(defun arglist-object-to-md-trees (object)
  (let* ((*document-uppercase-is-code* t)
         (tree (unwrap-plain-md
                (codify-and-link-tree
                 (parse-markdown
                  (let ((*document-downcase-uppercase-code* nil))
                    (prin1-to-markdown object)))))))
    ;; Remove inline code because if we want to typeset the entire
    ;; arglist in monospace, then it's redundant, and if we don't,
    ;; then it's just bad.
    (map-markdown-parse-tree '(:code)
                             '(:verbatim :image :mailto :reference :raw-html)
                             nil
                             (lambda (parent tree)
                               (declare (ignore parent))
                               (assert (parse-tree-p tree :code))
                               (values (rest tree) nil t))
                             tree)))

(defun map-dotted (fn list*)
  (if (listp list*)
      (loop for rest on list*
            do (funcall fn (car rest) nil)
               (unless (listp (cdr rest))
                 (funcall (cdr rest) t)))
      (funcall fn list* t)))

(defun mapcan-dotted (fn list)
  (let ((results ()))
    (map-dotted (lambda (x dotp)
                  (push (funcall fn x dotp) results))
                list)
    (apply #'append (reverse results))))


(defvar/auto *document-base-url* nil
  """When *DOCUMENT-BASE-URL* is non-NIL, this is prepended to all
  Markdown relative URLs. It must be a valid URL without query or
  fragment parts. For example,

      http://lisp.org/doc/

  but not either of the following:

      http://lisp.org/doc?a=1
      http://lisp.org/doc#fragment.

  Note that intra-page links using only URL fragments (e.g. `#a=1`)
  and explicit HTML links (e.g. `<a href="...">`) in Markdown are not
  affected.""")

(defun add-base-url (parse-tree)
  (if *document-base-url*
      (flet ((translate (parent tree)
               (declare (ignore parent))
               (ecase (first tree)
                 ((:explicit-link :reference)
                  (let ((source (pt-get tree :source)))
                    (assert source)
                    (unless (urlp source)
                      (setf (pt-get tree :source)
                            (append-to-url *document-base-url* source)))
                    tree)))))
        (multiple-value-bind (scheme authority path query fragment)
            (split-url *document-base-url*)
          (declare (ignore path))
          (unless (and scheme authority (null query) (null fragment))
            (error "~@<~S should have scheme and authority ~
                   but no query and fragment parts.~:@>"
                   '*document-base-url*)))
        (map-markdown-parse-tree '(:explicit-link :reference)
                                 '() nil #'translate parse-tree))
      parse-tree))


(defsection @overview-of-escaping (:title "Overview of Escaping")
  """Let's recap how escaping @CODIFICATION,
  [downcasing][\*document-downcase-uppercase-code*], and @LINKING
  works.

  - One backslash in front of a @WORD turns codification off. Use this
    to prevent codification of words such as \DOCUMENT, which is all
    uppercase hence @CODIFIABLE, and it names an exported symbol hence
    it is @INTERESTING.

  - One backslash right after an opening backtick turns autolinking
    off.

  - Two backslashes right after an opening backtick turns autolinking
    and downcasing off. Use this for things that are not Lisp code but
    which need to be in a monospace font."""
  """In the following examples, capital C/D/A letters mark the presence,
  and a/b/c the absence of codification, downcasing, and autolinking
  assuming all these features are enabled by
  *DOCUMENT-UPPERCASE-IS-CODE*, *DOCUMENT-DOWNCASE-UPPERCASE-CODE*,
  and *DOCUMENT-LINK-CODE*.

      DOCUMENT                => [`document`][1234]    (CDA)
      \DOCUMENT               => DOCUMENT              (cda)
      `\DOCUMENT`             => `document`            (CDa)
      `\\DOCUMENT`            => `DOCUMENT`            (Cda)
      [DOCUMENT][]            => [`document`][1234]    (CDA)
      [\DOCUMENT][]           => [DOCUMENT][1234]      (cdA)
      [`\DOCUMENT`][]         => [`document`][1234]    (CDA) *
      [`\\DOCUMENT`][]        => [`DOCUMENT`][1234]    (CdA)
      [DOCUMENT][dislocated]  => `document`            (CDa)

  Note that in the example marked with `\*`, the single backslash,
  which would normally turn autolinking off, is ignored because it is
  in an explicit link.""")


(defsection @document-implementation-notes
    (:title "Documentation Generation Implementation Notes")
  """Documentation Generation is supported on ABCL, AllegroCL, CLISP,
  \CCL, CMUCL, ECL and SBCL, but their outputs may differ due to the
  lack of some introspective capability. SBCL generates complete
  output. See ARGLIST, DOCSTRING, DOCTITLE and SOURCE-LOCATION for
  implementation notes. See also DEFINE-DOCOVER, which can paper over
  the differences.

  In addition, CLISP does not support the ambiguous case of
  @BROWSING-LIVE-DOCUMENTATION because the current implementation
  relies on Swank to list definitions of symbols (as
  [VARIABLE][locative], [FUNCTION][locative], etc), and that simply
  doesn't work.""")


(defun pax-std-env (fn)
  (standard-transcribe-dynenv
   (lambda ()
     (let ((*document-downcase-uppercase-code* nil)
           (*document-mark-up-signatures* t)
           (*document-url-versions* '(2 1))
           (*document-index-sections* :homeless-documentable)
           (*transcribe-check-consistency* (featurep :sbcl))
           (*browse-safe-functions* *browse-safe-functions*))
       ;; KLUDGE: There are multiple transcripts that rely on these
       ;; definitions, but they cannot be left around because they are
       ;; recognized by @BROWSING-LIVE-DOCUMENTATION as "PAX Entry
       ;; Points".
       (defsection @test (:title "Test" :export nil)
         (@famous-people section)
         (einsum function))
       (defsection @famous-people (:title "Famous People"
                                   :concepts (@albert-einstein))
         "Let's start with one the most famous, Albert Einstein.")
       (unwind-protect
            (funcall fn)
         (locally
             (declare (special @test @famous-people @random))
           (setq @test nil)
           (setq @famous-people nil)
           (setq @random nil)))))))
