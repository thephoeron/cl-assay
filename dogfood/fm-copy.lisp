;;;; A verbatim copy of cl-feature-matrix's VIRTUAL-SYMBOL structure and its
;;;; PRINT-OBJECT method (src/reader.lisp), assayed without loading the
;;;; library (whose Eclector dependency isn't installed here).
(defpackage #:fm-copy (:use #:cl) (:local-nicknames (#:gen #:cl-assay/gen)))
(in-package #:fm-copy)
(defstruct (virtual-symbol (:constructor %make-virtual-symbol (package name)))
  "A symbol read under a profile, in a package that isn't COMMON-LISP or
KEYWORD.  Virtual symbols are unique per reader session, so EQ works within
one session."
  (package "" :type string)
  (name "" :type string))
(defmethod print-object ((s virtual-symbol) stream)
  (if *print-escape*
      (format stream "#<V ~a::~a>" (virtual-symbol-package s) (virtual-symbol-name s))
      (format stream "~a::~a" (virtual-symbol-package s) (virtual-symbol-name s))))
(cl-assay:print-result
 (cl-assay:check-readable-printing
  'virtual-symbol
  :instances (gen:map #'%make-virtual-symbol (gen:string :min-length 1) (gen:string :min-length 1))
  :seed 1))
