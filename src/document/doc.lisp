(in-package :mgl-pax)

(in-readtable pythonic-string-syntax)

;;; Unicode definitions
#+#.(cl:if (cl:< 256 cl:char-code-limit) '(:and) '(:or))
(progn
  (note /m-> "→")
  (note /m--> "⟶")
  (note /m-- "–"))
;;; ASCII definitions
#-#.(cl:if (cl:< 256 cl:char-code-limit) '(:and) '(:or))
(progn
  (note /m-> "->")
  (note /m--> "-->")
  (note /m-- "--"))

(note /renders-as "/M-->")
(note /lists "/M-->")
(note /note "_Note_:")
(note /warning "__Warning__:")
(note /experimental "_(EXPERIMENTAL)_")


;;;; Generate the READMEs and HTML docs.

(defun pax-pages* (format &key (output-dir ""))
  (let ((source-uri-fn (make-git-source-uri-fn
                        :mgl-pax
                        "https://github.com/melisgl/mgl-pax"))
        (pax-file (ecase format
                    ((:plain) "README")
                    ((:markdown) "README.md")
                    ((:html) "doc/pax-manual.html")
                    ((:pdf)
                     (if (string= *pandoc-output-format* "pdf")
                         "pax-manual.pdf"
                         "test/data/pax-manual.tex"))))
        (output-dir (asdf:system-relative-pathname "mgl-pax" output-dir)))
    `((:objects (, @pax-manual)
       :output (,(merge-pathnames pax-file output-dir)
                ,@*default-output-options*)
       ,@(when (eq format :markdown)
           '(:header-fn print-pax-markdown-header
             :footer-fn print-markdown-footer))
       :uri-fragment ,pax-file
       :source-uri-fn ,source-uri-fn))))

(defun print-pax-markdown-header (stream)
  (format stream "![](web/pax-logo.jpg)~%~%"))

(defun update-pax-readmes (&key (output-dir ""))
  (let ((*document-url-versions* '(1))
        (*document-downcase-uppercase-code* nil))
    (document (pax-sections)
              :pages (pax-pages* :plain :output-dir output-dir)
              :format :plain)
    (document (pax-sections)
              :pages (pax-pages* :markdown :output-dir output-dir)
              :format :markdown)))

#+nil
(progn
  (asdf:load-system :mgl-pax/full)
  (time (update-pax-readmes))
  (time
   (let ((*document-downcase-uppercase-code* t))
     (update-asdf-system-html-docs (pax-sections)
                                   :mgl-pax :pages (pax-pages* :html)
                                   :update-css-p t :style :charter)))
  (time
   (let ((pax:*document-downcase-uppercase-code* t))
     (document (pax-sections) :pages (pax-pages* :pdf) :format :pdf))))
