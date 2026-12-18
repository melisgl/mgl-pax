(in-package :mgl-pax)

;;;; USE-PACKAGEs that were not available in MGL-PAX-BOOTSTRAP.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package '#:autoload)
  (use-package '#:named-readtables)
  (use-package '#:pythonic-string-reader))


(in-readtable pythonic-string-syntax)

;;;; Utilities

(defun ensure-list (object)
  (if (listp object)
      object
      (list object)))

#+(or allegro clisp)
(defvar *used*)

(defmacro load-time-value* (form)
  "Like LOAD-TIME-VALUE, but evaluate FORM exactly once."
  ;; The standard is not clear on whether LOAD-TIME-VALUE may evaluate
  ;; its argument zero times. Allegro and CLISP seem to need some
  ;; prodding to avoid that.
  ;;
  ;; Second, we rule out the problematic "same list" case in the spec
  ;; by including a GENSYM in the form.
  #+(or allegro clisp) `(setq *used* (load-time-value (progn ',(gensym) ,form)))
  #-(or allegro clisp) `(load-time-value (progn ',(gensym) ,form)))

(defmacro mark-this-source-location (xref)
  `(load-time-value*
    (when (or *compile-file-truename* *load-truename*)
      (setf (definition-property ,xref 'source-location)
            (this-source-location)))))

;;; Use trivial-macroexpand-all?
(defun macroexpand-all (form &optional env)
  (declare (ignorable env))
  #+sbcl (sb-cltl2:macroexpand-all form env)
  #+abcl (ext:macroexpand-all form env)
  #+(and allegro (version>= 8 0)) (excl::walk-form form)
  #+(and allegro (not (version>= 8 0))) (excl::walk form)
  #+ccl (ccl:macroexpand-all form env)
  #+clasp (ext:macroexpand-all form env)
  #+clisp (ext:expand-form form)
  #+cmucl (walker:macroexpand-all form)
  ;; https://gitlab.com/embeddable-common-lisp/ecl/-/work_items/864
  #+ecl (walker:macroexpand-all form)
  #+lispworks (walker:walk-form form)
  #-(or sbcl abcl allegro ccl clisp clasp cmucl ecl lispworks)
  (macroexpand form env))

(defmacro without-redefinition-warnings (&body body)
  #+sbcl
  `(locally
       (declare (sb-ext:muffle-conditions sb-kernel:redefinition-warning))
     (handler-bind ((sb-kernel:redefinition-warning #'muffle-warning))
       ,@body))
  #-sbcl
  `(progn ,@body))


(without-redefinition-warnings
  (defgeneric concept-keys* (object)
    (:method (object)
      ()))
  (defgeneric multiplexing-concept-keys* (object)
    (:method (object)
      ())))


(defun section-entries (section)
  "A list of Markdown docstrings and [XREF][class]s in the order they
  occurred in DEFSECTION. :SPLICEs are reevaluated."
  (let ((%entries (slot-value section '%entries)))
    (cond ((find :splice %entries)
           (assert (eq (pop %entries) '%to-xref))
           (splice-section-entries %entries))
          ((eq (first %entries) '%to-xref)
           (setf (slot-value section '%entries)
                 (mapcar #'section-entry-to-xref (rest %entries))))
          (t
           %entries))))

(defun splice-section-entries (entries)
  (mapcar #'section-entry-to-xref
          (loop while entries
                append (let ((entry (pop entries)))
                         (if (eq entry :splice)
                             (eval (pop entries))
                             (list entry))))))

(defun section-entry-to-xref (entry)
  (if (listp entry)
      ;; CHECK-SECTION-ENTRIES made sure this will work.
      (destructuring-bind (name locative) entry
        (xref name locative))
      entry))


(defsection @pax-manual (:title "PAX Manual")
  (@introduction section)
  (@links-and-systems section)
  (@emacs-setup section)
  (@background section)
  (@basics section)
  (@pax-locatives section)
  (@navigating-in-emacs section)
  (@generating-documentation section)
  (@transcripts section)
  (@parsing section)
  (@extension-api section))

(define-glossary-term @slime (:title "SLIME"
                              :url "https://slime.common-lisp.dev/"))

(define-glossary-term @sly (:title "SLY"
                            :url "https://github.com/joaotavora/sly"))

(define-glossary-term @m-.
    (:title "`\\\\M-.`"
     :url "http://common-lisp.net/project/slime/doc/html/Finding-definitions.html#Finding-definitions"))

(define-glossary-term @quicklisp (:title "Quicklisp"
                                  :url "https://quicklisp.org/"))

(define-glossary-term @oaoo (:title "OAOO"
                             :url "http://c2.com/cgi/wiki?OnceAndOnlyOnce"))

(define-glossary-term @markdown
    (:title "Markdown"
     :url "https://daringfireball.net/projects/markdown/"))

(define-glossary-term @w3m
    (:title "w3m"
     :url "https://emacs-w3m.github.io/info/emacs-w3m.html"))

(define-glossary-term @untangled-lp
    (:title "untangled LP"
     :url "https://quotenil.com/untangling-literate-programming.html"))

(define-glossary-term @pax-development-style
    (:title "PAX development style"
     :url "https://quotenil.com/multifaceted-development.html"))

(defsection @introduction (:title "Introduction")
  """_What if documentation were code?_

  If some narrative glued docstrings together, we'd be able to develop
  and explore the code alongside its documentation. The main tool that
  PAX provides for this is DEFSECTION:

  ```
  (defsection @foo-random-manual (:title "Foo Random manual")
    "Foo Random is a random number generator library."
    (foo-random-state class)
    (uniform-random function)
    (@foo-random-examples section))
  ```

  Like the one above, sections can have docstrings and
  [references][dref::@dref-manual] to
  definitions (e.g. `(UNIFORM-RANDOM FUNCTION)`). These are the glue.
  To support interactive development, PAX

  - makes @SLIME's or @SLY's @M-. work with references and

  - adds a documentation browser.

  See @EMACS-SETUP.

  Beyond interactive workflows, @GENERATING-DOCUMENTATION from
  sections and all the referenced items in Markdown or HTML format is
  also implemented.

  PAX [emphasizes the narrative][@pax-development-style] much like
  Literate Programming, but it is an @UNTANGLED-LP system.

  ##### Docstrings

  PAX automatically recognizes and [marks up code][@codification] with
  backticks and [links][@linking] names in code to their definitions.
  Take, for instance, SBCL's ABORT function, whose docstring is
  written in the usual style, uppercasing names of symbols:

  ```
  (docstring #'abort)
  => "Transfer control to a restart named ABORT, signalling
  a CONTROL-ERROR if none exists."
  ```

  Note how in the generated documentation, ABORT is set with a
  monospace font, while `\CONTROL-ERROR` is @AUTOLINKed:

  - \[function\] **\ABORT** *\\&OPTIONAL \CONDITION*

      Transfer control to a restart named `ABORT`, signalling
      a [`\CONTROL-ERROR`][6bc0] if none exists.

    [6bc0]: http://www.lispworks.com/documentation/HyperSpec/Body/e_contro.htm "CONTROL-ERROR CONDITION"

  The following [transcript][@transcripts] shows the raw Markdown for
  the previous example.

  ```
  (document #'abort :format :markdown)
  .. - [function] **ABORT** *&OPTIONAL CONDITION*
  ..
  ..     Transfer control to a restart named `ABORT`, signalling
  ..     a [`CONTROL-ERROR`][7c2c] if none exists.
  ..
  ..   [7c2c]: http://www.lispworks.com/documentation/HyperSpec/Body/e_contro.htm "CONTROL-ERROR (MGL-PAX:CLHS CONDITION)"
  ..
  ```

  ##### A Complete Example

  Here is an example of how it all works together:"""
  (foo-random-example (include #.(asdf:system-relative-pathname
                                  :mgl-pax "src/base/foo-random-example.lisp")
                               :header-nl "```" :footer-nl "```"))
  """Note how `(VARIABLE *FOO-STATE*)` in the DEFSECTION form both
  exports `*FOO-STATE*` and includes its documentation in
  `@FOO-RANDOM-MANUAL`. The symbols [VARIABLE][locative] and
  [FUNCTION][locative] are just two instances of DREF::@LOCATIVEs,
  used in DEFSECTION to refer to definitions tied to symbols.

  `(DOCUMENT @FOO-RANDOM-MANUAL)` generates fancy Markdown or HTML
  output with [automatic markup][\*document-uppercase-is-code\*
  variable] and @AUTOLINKs uppercase @WORDs found in docstrings,
  numbers sections, and creates a table of contents.

  One can even generate documentation for different but related
  libraries at the same time with the output going to different files
  but with cross-page links being automatically added for symbols
  mentioned in docstrings. In fact, this is what @PAX-WORLD does. See
  @GENERATING-DOCUMENTATION for some convenience functions to cover
  the most common cases.

  The [transcript][@transcripts] in the code block tagged with
  `cl-transcript` is automatically checked for up-to-dateness when
  documentation is generated.""")

(defsection @links-and-systems (:title "Links and Systems")
  "The official repository is <https://github.com/melisgl/mgl-pax>, and
  this document is available in various formats on
  <https://fixnum.com> for the latest version. There is also a [PAX
  channel][pax-yt] on YouTube with a couple of videos.

    [pax-yt]: https://www.youtube.com/playlist?list=PLxbqYr4DvjX68AEdLky4IiHG69VJu6f5s

  PAX is built on top of the [DRef library]
  [DREF::@DREF-MANUAL]. See <https://github.com/melisgl/dref>.

  - _Installation for deployment_

      The base system is [mgl-pax][asdf:system]. It has very few
      dependencies and is sufficient as a dependency for systems using
      the @BASICS to add documentation. This is to keep deployed code
      small. To install only the bare minimum, with no intention of
      using @NAVIGATING-IN-EMACS, @GENERATING-DOCUMENTATION,
      @BROWSING-LIVE-DOCUMENTATION or using @TRANSCRIPTS, under
      Quicklisp for example, PAX could be installed with

          (ql:quickload \"mgl-pax\")

  - _Installation for development_

      The heavier dependencies are on the other systems, which
      correspond to the main functionalities provided, intended to be
      used primarily during development. To install the dependencies
      for all features under Quicklisp, do

          (ql:quickload \"mgl-pax/full\")

      Having thus installed the dependencies, it is enough to load the
      base system, which will autoload the other systems as necessary."
  ("mgl-pax" asdf:system)
  ("mgl-pax/navigate" asdf:system)
  ("mgl-pax/document" asdf:system)
  ("mgl-pax/web" asdf:system)
  ("mgl-pax/transcribe" asdf:system)
  ("mgl-pax/full" asdf:system))

(defsection @emacs-setup (:title "Emacs Setup")
  """Here is a quick recipe for setting up PAX for use via @SLIME or
  @SLY to take advantage of the [conveniences on
  offer][@EMACS-FUNCTIONALITY]. Conversely, there is no need to do any
  of this just to use DEFSECTION, write docstrings and for
  @GENERATING-DOCUMENTATION.

  If PAX was installed from @QUICKLISP, then evaluate this in CL to
  [install][install-pax-elisp] the Elisp code in a stable location:

      (mgl-pax:install-pax-elisp "~/quicklisp/")

  Assuming the Elisp file is in the `~/quicklisp/` directory, add
  something like this to your `.emacs`:

  ```elisp
  (add-to-list 'load-path "~/quicklisp/")
  (require 'mgl-pax)
  (global-set-key (kbd "C-.") 'mgl-pax-document)
  (global-set-key (kbd "s-x t") 'mgl-pax-transcribe-last-expression)
  (global-set-key (kbd "s-x r") 'mgl-pax-retranscribe-region)
  ```

  Alternatively, with `\use-package`:

  ```elisp
  (use-package mgl-pax
    :load-path "~/quicklisp"
    :after (:any slime sly)
    :demand t
    :bind (("C-." . mgl-pax-document)
           ("s-x t" . mgl-pax-transcribe-last-expression)
           ("s-x r" . mgl-pax-retranscribe-region)))
  ```

  When @BROWSING-WITH-OTHER-BROWSERS, for clicking on the locative
  next to a definition to visit the corresponding source location in
  Emacs, permission needs to be given:

  ```elisp
  (setq slime-enable-evaluate-in-emacs t)
  ```

  or, with @SLY:

  ```elisp
  (setq sly-enable-evaluate-in-emacs t)
  ```

  See @EMACS-BACKENDS for how PAX chooses between them and for what
  SLY needs on the Lisp side."""
  (@emacs-functionality section)
  (@emacs-quicklisp section)
  (@emacs-loading section)
  (@emacs-backends section)
  (@emacs-keys section))

(defsection @emacs-functionality (:title "Functionality Provided")
  "- For @NAVIGATING-IN-EMACS, loading `mgl-pax` extends the client's
    @M-. (`slime-edit-definition` or `sly-edit-definition`) to handle
    references. There are no related variables to customize.

  - For @BROWSING-LIVE-DOCUMENTATION, `mgl-pax-browser-function` and
    `mgl-pax-web-server-port` can be customized in Elisp. To browse
    within Emacs, choose `w3m-browse-url` (see @W3M), and make sure
    both the w3m binary and the w3m Emacs package are installed. On
    Debian, simply install the `w3m-el` package. With other browser
    functions, a [HUNCHENTOOT][package] web server is started.

  - See @TRANSCRIBING-WITH-EMACS for how to use the transcription
    features. There are no related variables to customize.

  Independently from the Common Lisp side, the Elisp functions
  `mgl-pax-hideshow-documentation` and `mgl-pax-hideshow-comments`
  help focus on the code only by folding or unfolding
  MGL-PAX:DEFSECTION, MGL-PAX:DEFINE-GLOSSARY-TERM forms and long
  strings, or comments.")

(defsection @emacs-quicklisp (:title "Installing from Quicklisp")
  """If you installed PAX with Quicklisp, the location of `mgl-pax.el`
  may change with updates, and you may want to copy the current
  version of `mgl-pax.el` and the distributed Elisp files to a stable
  location by evaluating this in CL:

      (mgl-pax:install-pax-elisp "~/quicklisp/")

  If working from, say, a git checkout, there is no need for this
  step."""
  (install-pax-elisp function))

(defsection @emacs-loading (:title "Loading PAX")
  """Assuming the Elisp file is in the `~/quicklisp/` directory, add
  something like this to your `.emacs`:

  ```elisp
  (add-to-list 'load-path "~/quicklisp/")
  (require 'mgl-pax)
  ```

  If the Elisp variable `mgl-pax-autoload` is true (the default), then
  PAX will be loaded in the connected Lisp on-demand via @SLIME or @SLY.

  If loading fails, `mgl-pax` will be unloaded from Emacs and any
  [overridden key bindings][@EMACS-KEYS] restored.""")

(defsection @emacs-backends (:title "Emacs Backends")
  """Client-specific code is loaded when the corresponding client
  (@SLIME or @SLY) is loaded into Emacs.

  When `mgl-pax` is loaded into Emacs, it loads the backends for
  @SLIME and @SLY (in that order) if the `slime` and `sly` features
  are loaded. If they are not yet available, loading the corresponding
  backends is deferred until they are.

  When a backend is loaded into Emacs and `mgl-pax-backend` is `nil`,
  `mgl-pax-backend` is set to `:slime` or `:sly` appropriately.

  One may also choose explicitly by setting the Elisp variable
  `mgl-pax-backend` to either `:slime` or `:sly`. However, PAX never
  loads SLIME or SLY itself.

  > /NOTE When using @SLY, Swank is still used but only for
  > introspection via the [DRef][dref::@dref-manual] library. No Swank
  > server is started.""")

;;; This is not a DEFVAR so that it picks up version changes on
;;; reload. Set to NIL by the DONT-CHECK restart.
(defparameter *pax-version*
  (with-open-file (s (asdf:system-relative-pathname
                      "mgl-pax" "version.lisp-expr"))
    (read s)))

(defparameter *pax-elisp-files*
  '("mgl-pax.el" "mgl-pax-slime.el" "mgl-pax-sly.el"))

(defun install-pax-elisp (target-dir)
  "Install `mgl-pax.el` and the @EMACS-BACKENDS it may load
  (`mgl-pax-slime.el` and `mgl-pax-sly.el`) in TARGET-DIR."
  (let ((target-dir (uiop:ensure-directory-pathname target-dir)))
    (dolist (file *pax-elisp-files*)
      (let ((source (asdf:system-relative-pathname
                     "mgl-pax" (format nil "src/~A" file)))
            (target (merge-pathnames file target-dir)))
        (with-open-file (s target :direction :output :if-does-not-exist :create
                                  :if-exists :supersede)
          (dolist (line (uiop:read-file-lines source))
            (if (string= line "(setq mgl-pax-version (mgl-pax-read-version))")
                (format s "(setq mgl-pax-version '~S)~%" *pax-version*)
                (write-line line s)))))))
  nil)


(defun check-pax-elisp-version (pax-elisp-version)
  (when *pax-version*
    ;; For upgrading from versions where the version was a list.
    (when (listp pax-elisp-version)
      (setq pax-elisp-version (uiop:unparse-version pax-elisp-version)))
    (unless (equal pax-elisp-version *pax-version*)
      (restart-case
          (cerror "Ignore version mismatch."
                  "~@<In Emacs, mgl-pax-version is ~S, ~
                  which is different from the CL version ~S. ~
                  You may need to ~S if this had been done before, ~
                  and M-x mgl-pax-reload in any case. ~
                  See ~S for more.~:@>"
                  pax-elisp-version *pax-version* 'install-pax-elisp
                  '@emacs-setup)
        (dont-check ()
          :report (lambda (stream)
                    (format stream "Turn off version checking."))
          ;; ... until this file is loaded again.
          (setq *pax-version* nil)))))
  t)


(defsection @emacs-keys (:title "Setting up Keys")
  """The recommended key bindings are

  ```
  (global-set-key (kbd "C-.") 'mgl-pax-document)
  (global-set-key (kbd "s-x t") 'mgl-pax-transcribe-last-expression)
  (global-set-key (kbd "s-x r") 'mgl-pax-retranscribe-region)
  ```

  The global key bindings above are global because their commands work
  in any mode. If that's not desired, one may bind `\\C-.` locally in
  all @SLIME related modes like this (swap out `slime` for `sly` if
  using @SLY):

  ```elisp
  (slime-bind-keys slime-parent-map nil '(("C-." mgl-pax-document)))
  ```

  If the customizable variable `mgl-pax-hijack-slime-doc-keys` is
  true, then upon loading `mgl-pax`, the following changes are made to
  `slime-doc-map` (assuming it's bound to `C-c C-d`):

  - `C-c C-d a`: replaces `slime-apropos` with `mgl-pax-apropos`
  - `C-c C-d z`: replaces `slime-apropos-all` with `mgl-pax-apropos-all`
  - `C-c C-d p`: replaces `slime-apropos-package` with `mgl-pax-apropos-package`
  - `C-c C-d f`: replaces `slime-describe-function` with `mgl-pax-document`
  - `C-c C-d d`: replaces `slime-describe-symbol` with
     `mgl-pax-hideshow-documentation`
  - `C-c C-d c`: installs `mgl-pax-hideshow-comments`
  - `C-c C-d u`: installs `mgl-pax-edit-parent-section`

  Calling `mgl-pax-unhijack-slime-doc-keys` reverts these changes.

  For @SLY, the function `mgl-pax-hijack-sly-doc-keys` (controlled by
  the variable `mgl-pax-hijack-sly-doc-keys` the same way) makes the
  same changes to `sly-doc-map` with `sly-apropos` and so on in place
  of the `slime-` commands, and `mgl-pax-unhijack-sly-doc-keys`
  reverts them. @SLY binds only the control variants (e.g. `C-c C-d
  C-a`), so PAX binds the plain ones (`C-c C-d a`) as well where they
  are free.""")

(defsection @background (:title "Background")
  """As a user, I frequently run into documentation that's incomplete
  and out of date, so I tend to stay in the editor and explore the
  code by jumping around with @SLIME's or @SLY's
  @M-. (`slime-edit-definition` or `sly-edit-definition`). As a
  library author, I spend a great deal of time polishing code but
  precious little writing documentation.

  In fact, I rarely write anything more comprehensive than docstrings
  for exported stuff. Writing docstrings feels easier than writing a
  separate user manual, and they are always close at hand during
  development. The drawback of this style is that users of the library
  have to piece the big picture together themselves.

  That's easy to solve, I thought, let's just put all the narrative
  that holds docstrings together in the code and be a bit like a
  Literate Programmer turned inside out. The original prototype, which
  did almost everything I wanted, was this:

  ```
  (defmacro defsection (name docstring)
    `(defun ,name () ,docstring))
  ```

  Armed with this [DEFSECTION][dislocated], I soon found myself
  organizing code following the flow of user-level documentation and
  relegated comments to implementation details entirely. However, some
  parts of [`DEFSECTION`][dislocated] docstrings were just listings of
  all the functions, macros and variables related to the narrative,
  and this list was repeated in the DEFPACKAGE form complete with
  little comments that were like section names. A clear violation of
  @OAOO, one of them had to go, so [DEFSECTION][dislocated] got a list
  of symbols to export.

  That was great, but soon I found that the listing of symbols is
  ambiguous if, for example, a function, a compiler macro and a class
  were named by the same symbol. This did not concern exporting, of
  course, but it didn't help readability. Distractingly, on such
  symbols, `\\M-.` was popping up selection dialogs. There were two
  birds to kill, and the symbol got accompanied by a type, which was
  later generalized into the concept of locatives:

  ```
  (defsection @introduction ()
    "A single line for one man ..."
    (foo class)
    (bar function))
  ```

  After a bit of elisp hacking, `\\M-.` was smart enough to
  disambiguate based on the locative found in the vicinity of the
  symbol, and everything was good for a while.

  Then, I realized that sections could refer to other sections if
  there were a SECTION locative. Going down that path, I soon began to
  feel the urge to generate pretty documentation as all the necessary
  information was available in the DEFSECTION forms. The design
  constraint imposed on documentation generation was that following
  the typical style of upcasing symbols in docstrings, there should be
  no need to explicitly mark up links: if `\\M-.` works, then the
  documentation generator shall also be able to figure out what's
  being referred to.

  I settled on @MARKDOWN as a reasonably non-intrusive format, and a
  few thousand lines later PAX was born. Since then, DREF::@LOCATIVEs
  and DREF::@REFERENCEs were factored out into the [DRef][
  DREF::@DREF-MANUAL] library to let PAX focus on `\\M-.` and
  documentation.""")


(defsection @basics (:title "Basics")
  "Now let's examine the most important pieces."
  (defsection macro)
  (*discard-documentation-p* variable)
  (define-package macro)
  (define-glossary-term macro)
  (note macro)
  (define-docover macro))


;;;; NOTE

;;; We could hide the global NOTE macro with a MACROLET for
;;; MACROEXPAND-ALL, but on ECL it does not expand MACROLETs
;;; (https://gitlab.com/embeddable-common-lisp/ecl/-/work_items/722).
(defvar *expanding-note-markers-p* nil)

(defmacro note (&body args &environment env)
  """Define a note, which is like a Lisp comment, but which may have a
  global name and docstring and it may wrap arbitrary code. Named
  notes can be referred to with the NOTE locative.

  > /NOTE NOTE is experimental and, as such, subject to change.

  Notes are intended to help reduce the distance between code and its
  documentation when there is no convenient definition docstring to
  use nearby.

  ```cl-transcript (:dynenv pax-std-env)
  (note /xxx "We change the package."
    (in-package :mgl-pax))
  ==> #<PACKAGE "MGL-PAX">
  (values (docstring (dref '/xxx 'note)))
  => "We change the package."
  ```

  The [DOCSTRING][function] of a note is its own docstring
  concatenated with docstrings of other notes in the lexical scope of
  BODY (see Parsing of args below).

  Notes are auto-included by DOCUMENT: a @SPECIFIC-LINK to a note is
  equivalent to including it with the DOCSTRING locative. Thus, NOTE
  can double as a tool to avoid boilerplate. An @UNSPECIFIC-LINK to a
  note has no effect.

  __Parsing of ARGS__

  - If the first element of ARGS is not a string, then it is a NAME (a
    non-NIL SYMBOL) or a name with options, currently destructured
    as `(NAME &KEY JOIN)`. By convention, NAME starts with `\\/` to
    distinguish them from e.g. SECTION-NAMEs.

      JOIN is PRINCed before the docstring of a child note is output.
      Its default value is a string of two newline characters.

  - The next element of ARGS is a [Markdown docstring][
    @markdown-in-docstrings].

  - The rest of ARGS is the BODY. If BODY is empty, it's taken to be
    NIL.

  - It is an error if neither NAME nor DOCSTRING is specified.

  > /NOTE Named and nameless notes can contain other named or
  > nameless notes without restriction, but nameless notes without a
  > lexically enclosing named note are just an [implicit progn][clhs]
  > with BODY, and their docstring is discarded.

  __Evaluation semantics__

  - The definition is made at load-time and evaluation time, not at
    compile-time (this is all like e.g. DEFUN) but regardless of
    whether the NOTE is a [top level form][clhs], which is unlike
    anything, really.

  - NOTE can occur in any evaluated position and it does not change
    its BODY's run-time behaviour or introduce any run-time
    overhead.

  - [Top level forms][clhs] remain top level when wrapped in NOTE.

  - The names of NOTEs live in the same global namespace regardless of
    nesting or whether they are [top level forms][clhs].

  > /NOTE If NOTE occurs as a [top level form][clhs], then its
  > SOURCE-LOCATION is reliably recorded. Else, the quality of the
  > source location varies, but it is at least within the right top
  > level form on all implementations. On SBCL, exact source location
  > is supported.

  __Overdone example__

  ```cl-transcript (:dynenv pax-std-env)
  (note /how-to-add-1
    "This is a seriously overdone example."
    (defun 1+* (x)
      ;; This is a specific link to the /HOW-TO-ADD-1 NOTE (the naming
      ;; convention should prevent multiple definitions). Thus, its
      ;; docstring gets auto-included by DOCUMENT.
      "Adds 1 to X. /HOW-TO-ADD-1"
      (if (stringp x)
          (note (/subnote :join #\Newline)
            "- If X is a STRING, then it is parsed as a REAL number."
            (let ((obj (read-from-string x)))
              (note "It is an error if X does not contain a REAL."
                (unless (realp obj)
                  (assert nil)))
              (1+ obj)))
          (note "- Else, X is assumed to be a REAL number, and we simply
                   add 1 to it."
            (1+ x)))))

  (1+* "7")
  => 8
  ```

  The docstring is joined with the lexically contained notes:

  ```cl-transcript (:dynenv pax-std-env)
  (values (docstring (dref '/how-to-add-1 'note)))
  => "This is a seriously overdone example.

  - If X is a STRING, then it is parsed as a REAL number.
  It is an error if X does not contain a REAL.

  - Else, X is assumed to be a REAL number, and we simply
  add 1 to it."

  (values (docstring (dref '/subnote 'note)))
  => "- If X is a STRING, then it is parsed as a REAL number.
  It is an error if X does not contain a REAL."
  ```

  And DOCUMENT auto-includes @SPECIFIC-LINKs to NOTEs:

  ```cl-transcript (:dynenv pax-std-env)
  (document #'1+*)
  .. - [function] 1+* X
  ..
  ..     Adds 1 to X. This is a seriously overdone example.
  ..
  ..     - If X is a STRING, then it is parsed as a REAL number.
  ..     It is an error if X does not contain a REAL.
  ..
  ..     - Else, X is assumed to be a REAL number, and we simply
  ..     add 1 to it.
  ..
  => NIL
  ```"""
  ;; Expand BODY fully, mark expanded NOTEs with %NOTE-MARKER during
  ;; the expansion, and collect the markers. This scheme works even if
  ;; some NOTEs are expanded multiple times.
  ;;
  ;; The downside is that MACROEXPAND-ALL is not supported everywhere,
  ;; and even where it is, it may not support the ENV argument (See
  ;; "lexical environment support in macroexpand-all" in
  ;; MGL-PAX-TEST::TEST-NOTE).
  (if *expanding-note-markers-p*
      (expand-note-marker args)
      (multiple-value-bind (name join docstring body) (parse-note-args args)
        (if name
            (let* ((expanded
                     (let ((*expanding-note-markers-p* t))
                       ;; Using MACROEXPAND-ALL guarantees that all
                       ;; subnotes will be expanded, even on lazy
                       ;; interpreters and even subnotes buried in
                       ;; non-executed subforms such as a DEFUN.
                       (macroexpand-all `(locally ,@body) env)))
                   (tree (list* name join docstring
                                (collect-note-markers expanded))))
              ;; There is a single LOAD-TIME-VALUE for each tree of
              ;; NOTEs. Thus the evaluation order of multiple
              ;; LOAD-TIME-VALUEs does not affect us anymore
              ;; (https://github.com/melisgl/mgl-pax/issues/42).
              (really-expand-note
               args `((load-time-value* (install-note-tree ',tree)))))
            `(locally ,@body)))))

(defun expand-note-marker (args)
  (multiple-value-bind (name join docstring body) (parse-note-args args)
    `(%note-marker '(,name ,join ,docstring) ,@body)))

(defun collect-note-markers (form)
  (let ((children ()))
    (labels ((recurse (x)
               (when (consp x)
                 (cond ((eq (car x) 'quote))
                       ((eq (car x) '%note-marker)
                        (destructuring-bind ((quote (name join docstring))
                                             &rest body)
                            (cdr x)
                          (assert (eq quote 'quote))
                          (cond (name
                                 (push (list* name join docstring
                                              (collect-note-markers body))
                                       children))
                                (t
                                 (when docstring
                                   (push docstring children))
                                 (recurse body)))))
                       (t
                        (recurse (car x))
                        (recurse (cdr x)))))))
      (recurse form))
    (nreverse children)))

(defun really-expand-note (args &optional extra-splice)
  (multiple-value-bind (name join docstring body) (parse-note-args args)
    (declare (ignore join docstring))
    `(,@(if name
            `(macrolet ((note (&body child-args)
                          (really-expand-note child-args)))
               (mark-this-source-location (xref ',name 'note)))
            '(progn))
      ,@extra-splice
      (locally ,@body))))

(defun parse-note-args (args)
  (let ((name0 nil)
        (join0 nil)
        (docstring0 nil)
        (body0 args))
    (when (and body0 (not (stringp (first body0))))
      (let ((name (pop body0)))
        (if (listp name)
            (destructuring-bind (name &key join) name
              (setq name0 name)
              (setq join0 join))
            (setq name0 name))
        (unless (and name0 (symbolp name0))
          (error "~@<NAME in NOTE must be a non-NIL symbol.~:@>"))))
    (when (and body0 (stringp (first body0)))
      (setq docstring0 (pop body0)))
    (unless (or name0 docstring0)
      (error "~@<In NOTE, at least one of NAME or DOCSTRING is required.~:@>"))
    (values name0 join0 docstring0 body0)))

(defstruct %note
  name
  join
  package
  ;; Child %NOTEs and docstrings in lexical order. The first element
  ;; is the note's own docstring if any.
  children)

(defun install-note-tree (node)
  (destructuring-bind (name join docstring &rest children) node
    (let* ((xref (xref name 'note))
           (note (or (definition-property xref 'note)
                     (setf (definition-property xref 'note)
                           (make-%note :name name)))))
      (assert (eq (%note-name note) name))
      (setf (%note-join note) join
            (%note-package note) *package*)
      (setf (%note-children note)
            (nconc (when docstring (list docstring))
                   (loop for child in children
                         collect (if (stringp child)
                                     child
                                     (install-note-tree child)))))
      note)))


;;;; DOCOVER

;;; NAME -> (LOCATIVE SOURCE-LOCATION-FN . PLIST)*
(defvar *docovers* (make-hash-table :test #'equal))

(defmacro define-docover ((name locative) &body plist
                          &key princ-name arglist arglist-kind
                          docstring docstring-package
                          doctitle source-location &allow-other-keys)
  """In the context of a DOCUMENT call, *over*ride the documentation of the
  existing the definition designated by NAME and LOCATIVE or add a
  fallback definition that *cover*s for a missing definition.

  Properties in the [plist][clhs] PLIST override the corresponding
  properties during documentation generation. Example *override*:

  ```cl-transcript (:dynenv pax-std-env)
  (defun foo (x #+extra y)
    "doc"
    (declare (ignore x #+win32 y)))

  ;; Ensure there is no DOCOVER override.
  (undefine-docover 'foo 'function)

  (document #'foo)
  .. - [function] FOO X
  ..
  ..     doc
  ..

  (define-docover (foo function)
    :arglist "x #+extra y")

  (document #'foo)
  .. - [function] FOO x #+extra y
  ..
  ..     doc
  ..

  (arglist #'foo)
  => (X)
  => :ORDINARY

  (arglist (dref 'foo '(docover function)))
  => NIL
  ```

  In the *cover* case , the function `FOO` is not defined but still
  needs to be documented e.g. because it exists on other platforms,
  then DEFINE-DOCOVER can still provide a dummy definition for
  DOCUMENT:

  ```cl-transcript (:dynenv pax-std-env)
  (fmakunbound 'foo)

  (define-docover (foo function)
    :arglist '(x #:|#+EXTRA| y)
    :arglist-kind :ordinary
    :docstring "doc")

  (document (xref 'foo 'function))
  .. - [function] FOO X #+EXTRA Y
  ..
  ..     doc
  ..
  ```

  In a DEFSECTION, `(FOO FUNCTION)` behaves similarly
  to `(DOCUMENT (XREF 'FOO 'FUNCTION))` above.

  The following properties are supported out of the box in PLIST:

  - :PRINC-NAME: If true, NAME is interpreted as a [string
    designator][clhs] and is PRINCed in the context of
    @MARKDOWN-OUTPUT and in URLs. This is not affected by e.g.
    *DOCUMENT-DOWNCASE-UPPERCASE-CODE*.

      For example, if you wish to document Elisp functions:

      ```cl-transcript (:dynenv pax-std-env)
      (define-docover ("my-elisp-fun" elisp-function)
        :princ-name t
        :arglist "(x &optional y)"
        :arglist-kind :string
        :docstring "doc")

      (document (dref "my-elisp-fun" '(pax:docover elisp-function)))
      .. - [elisp-function] my-elisp-fun (x &optional y)
      ..
      ..     doc
      ..
      => NIL
      ```

  - :ARGLIST: The first return value of the ARGLIST function when
    invoked on a DOCOVER definition. Normally, this is a list. If a
    STRING, it's PRINCed when DOCUMENTing (again, not affected by
    *DOCUMENT-DOWNCASE-UPPERCASE-CODE*).

  - :ARGLIST-KIND: The second return value of ARGLIST.

  - :DOCSTRING: The first return value of DOCSTRING.

  - :DOCSTRING-PACKAGE: The second return value of DOCSTRING.

  - :DOCTITLE: The return value of DOCTITLE.

  - :SOURCE-LOCATION: The return value of SOURCE-LOCATION.

  When any of these is omitted, the corresponding value is inherited
  from the real definition of NAME with LOCATIVE if one exists.

  > /NOTE To override e.g. `(FOO GENERIC-FUNCTION)` in DEFSECTION, one
  > must write `(DEFINE-DOCOVER (FOO GENERIC-FUNCTION) ...)`.
  > Writing `(DEFINE-DOCOVER (FOO FUNCTION) ...)` will not work.
  > Similarly, in the absence of a real definition @SPECIFIC-LINKs
  > must use the exact same locative: e.g. `[FOO][generic-function]`.
  > Linking with `[FOO][function]` will not work.

  See the DOCOVER locative for more."""
  (declare (ignore princ-name arglist arglist-kind docstring docstring-package
                   doctitle source-location))
  ;; Note that implementing this functionality in DEFSECTION (e.g.
  ;; using the LAMBDA locative) is not possible because the section
  ;; context is not always available. So, we establish a proper
  ;; (dummy) definition to hold the documentation override info. This
  ;; way M-. and linking works, too.
  `(ensure-docover ',name ',locative (this-source-location) (list ,@plist)))

(defun find-docover (name locative)
  (find locative (gethash name *docovers*) :key #'first :test #'equal))

(defun ensure-docover (name locative source-location-fn plist)
  (let ((entry (find-docover name locative)))
    (if entry
        (setf (cdr entry) (cons source-location-fn plist))
        (push (list* locative source-location-fn plist)
              (gethash name *docovers*))))
  name)

;;; This is not exported, as a DREF:UNBIND generic function could be better.
(defun undefine-docover (name locative)
  "Remove any DOCOVER registered by DEFINE-DOCOVER for NAME and LOCATIVE."
  (let ((entries (remove locative (gethash name *docovers*)
                         :key #'first :test #'equal)))
    (if entries
        (setf (gethash name *docovers*) entries)
        (remhash name *docovers*))
    name))
