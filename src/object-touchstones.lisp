;;;; src/object-touchstones.lisp — the :READABLE-PRINTING and :LOAD-FORM
;;;; touchstones.
;;;;
;;;; CLHS *PRINT-READABLY*: printing an object readably produces text that
;;;; the reader, with the standard readtable, turns into a similar object,
;;;; or else signals PRINT-NOT-READABLE; methods must not use #. when
;;;; *READ-EVAL* is false.  PRINT-OBJECT returns its object, and every
;;;; method must obey *PRINT-READABLY* (CLHS PRINT-OBJECT).  For
;;;; structures and standard objects, similarity "is application dependent
;;;; and hence is defined to be whatever these methods do" (ibid.), which
;;;; is why the comparison is the user's :TEST.
;;;;
;;;; CLHS MAKE-LOAD-FORM and 3.2.4.4: the file compiler calls MAKE-LOAD-FORM
;;;; for literal structure, standard and condition objects; the creation
;;;; form "should return an object that is equivalent"; and the file
;;;; compiler preserves EQLness of substructures within a file.

(in-package #:cl-assay)

(defun %default-object-test (a b)
  "The default comparison for the object touchstones: EQUIVALENT, and for two
structures, EQUALP (the same type and EQUALP slots, which compares strings
ignoring case)."
  (or (equivalent a b)
      (and (typep a 'structure-object) (typep b 'structure-object) (equalp a b))))

(defun %check-subject-class (subject test test-given-p touchstone)
  (unless (and (symbolp subject) (find-class subject nil))
    (error "~s does not name a class." subject))
  (when (and (not test-given-p) (subtypep subject 'standard-object))
    (error "~s is a standard class; the ~s touchstone needs :TEST, because two ~
            standard objects are only EQUIVALENT if they are the same object."
           subject touchstone))
  test)

(defun %test-holds-p (test a b clause)
  "Call TEST on A and B; an error from TEST is a violation of CLAUSE, since
it usually means A is incomplete (an unbound slot, say)."
  (handler-case (funcall test a b)
    (error (e)
      (violate clause "Comparing ~s with ~s signalled ~a" a b (%report e)))))

(defun %report (condition)
  (format nil "~a: ~a" (type-of condition)
          (handler-case (let ((*print-pretty* nil)) (princ-to-string condition))
            (error () "(the report itself failed)"))))

;;; ------------------------------------------------------------------
;;; Touchstone 4: readable printing

(defun %print-readably (object package read-eval)
  "Print OBJECT with standard syntax and *PRINT-READABLY* true.  Return
(:TEXT string), (:NOT-READABLE) or (:ERROR condition)."
  (with-standard-io-syntax
    (let ((*print-readably* t)
          (*package* package)
          (*read-eval* read-eval))
      (handler-case (list :text (prin1-to-string object))
        (print-not-readable () (list :not-readable))
        (error (e) (list :error e))))))

(defun %read-back (text package read-eval)
  "Read TEXT with standard syntax.  Return (:OBJECT object) or (:ERROR
condition); text left over after the object is an error."
  (with-standard-io-syntax
    (let ((*package* package)
          (*read-eval* read-eval))
      (handler-case
          (multiple-value-bind (object end) (read-from-string text)
            (if (string= "" (string-trim '(#\Space #\Tab #\Newline) (subseq text end)))
                (list :object object)
                (list :error (make-condition 'simple-error
                                             :format-control "Text left over after the object: ~s"
                                             :format-arguments (list (subseq text end))))))
        (error (e) (list :error e))))))

(define-touchstone :readable-printing
    (class &key instances (test #'%default-object-test test-given-p)
           (package (find-package "COMMON-LISP-USER")) (allow-not-readable t)
           (check-return t))
  "Instances of CLASS print readably or say they can't.  INSTANCES is a
generator of instances.  Printing with *PRINT-READABLY* true (in standard
syntax, in PACKAGE) must either signal PRINT-NOT-READABLE or produce text
that reads back as an object TEST finds similar; with *READ-EVAL* false, it
must not need #.; PRIN1 and PRINC with *PRINT-READABLY* false must not
signal; and PRINT-OBJECT must return the object, as its syntax in the CLHS
says.  With ALLOW-NOT-READABLE false, signalling PRINT-NOT-READABLE is
itself a failure, for classes that are meant to print readably.  TEST
defaults to EQUIVALENT, with EQUALP for structures; a standard class needs
its own TEST.

Implementation note: SBCL 2.6.11's own PRINT-OBJECT methods deviate from the
standard here, returning NIL for structures, standard objects and
conditions (and other non-object values for strings and symbols), so a
class that inherits SBCL's method fails RETURNS-OBJECT there.  CHECK-RETURN
NIL skips that clause, for when the failure is the implementation's rather
than the class's."
  (:clauses
   (reads-back "Text printed readably reads back without error."
               "CLHS *PRINT-READABLY*: the printed representation, seen by the reader with the standard readtable, produces an object")
   (similar "The object read back is similar to the original (by :TEST)."
            "CLHS *PRINT-READABLY*; for structures and standard objects similarity is whatever the methods do (CLHS PRINT-OBJECT)")
   (not-readable-condition "When an object can't be printed readably, the error signalled is a PRINT-NOT-READABLE."
                           "CLHS *PRINT-READABLY*: an error of type PRINT-NOT-READABLE is signaled")
   (prints-readably "The object prints readably (checked only with :ALLOW-NOT-READABLE NIL)."
                    "the class's documentation")
   (no-read-eval "With *READ-EVAL* false, the readable text doesn't need #."
                 "CLHS *PRINT-READABLY*")
   (returns-object "PRINT-OBJECT returns its object (skipped with :CHECK-RETURN NIL)."
                   "CLHS PRINT-OBJECT: print-object object stream => object (SBCL 2.6.11's own methods deviate)")
   (prints-normally "PRIN1 and PRINC with *PRINT-READABLY* false don't signal."
                    "convention: printing for people should always work"))
  (%check-subject-class class test test-given-p :readable-printing)
  (unless (generator-p instances)
    (error "The :READABLE-PRINTING touchstone needs :INSTANCES, a generator of instances of ~s." class))
  (values
   instances
   (lambda (object)
     (unless (typep object class)
       (error "The :INSTANCES generator gave ~s, which is not of type ~s." object class))
     ;; Ordinary printing.
     (dolist (printer (list #'prin1-to-string #'princ-to-string))
       (handler-case (let ((*print-readably* nil)) (funcall printer object))
         (error (e)
           (violate 'prints-normally "~a signalled ~a."
                    (if (eq printer #'prin1-to-string) "PRIN1" "PRINC") (%report e)))))
     ;; Readable printing, with *READ-EVAL* true and then false.
     (dolist (read-eval '(t nil))
       (destructuring-bind (kind &optional detail) (%print-readably object package read-eval)
         (ecase kind
           (:not-readable
            (unless allow-not-readable
              (violate 'prints-readably "~s signalled PRINT-NOT-READABLE~:[ with *READ-EVAL* false~;~]."
                       object read-eval)))
           (:error
            (violate 'not-readable-condition
                     "Printing readably~:[ with *READ-EVAL* false~;~] signalled ~a instead of PRINT-NOT-READABLE."
                     read-eval (%report detail)))
           (:text
            (destructuring-bind (kind result) (%read-back detail package read-eval)
              (ecase kind
                (:error
                 (if (and (not read-eval) (search "#." detail))
                     (violate 'no-read-eval "With *READ-EVAL* false, ~s printed as ~s, which needs #."
                              object detail)
                     (violate 'reads-back "~s printed readably as ~s, which reads back with ~a."
                              object detail (%report result))))
                (:object
                 (unless (%test-holds-p test result object 'similar)
                   (violate 'similar "~s printed readably as ~s, which reads back as ~s."
                            object detail result)))))))))
     ;; PRINT-OBJECT's value, checked last so that readability faults are
     ;; reported first.  (Calling PRINT-OBJECT directly is what the printer
     ;; does; the CLHS asks users not to, which an assay may ignore.)
     (when check-return
       (let ((value (let ((*print-readably* nil))
                      (print-object object (make-broadcast-stream)))))
         (unless (eq value object)
           (violate 'returns-object "PRINT-OBJECT returned ~s, not the object." value))))
     t)))

(defun check-readable-printing (class &rest options)
  "Assay CLASS against the :READABLE-PRINTING touchstone; see ASSAY."
  (apply #'assay :readable-printing class options))

;;; ------------------------------------------------------------------
;;; Touchstone 5: load forms

(defvar *literal* nil "The object the next compiled file holds as a literal.")
(defvar *loaded* nil "Where the compiled file stores its literal when loaded.")

(defmacro %literal ()
  "Expands to the current *LITERAL*, quoted: a literal object inserted at
macroexpansion time, so the file needs no #. and no printed form of it."
  `',*literal*)

(defun %compile-and-load-literal (object)
  "Compile a temporary file whose one form stores (LIST OBJECT OBJECT) as a
literal, load the fasl, and return (:LOADED list), or (:COMPILE-ERROR
condition) or (:LOAD-ERROR condition)."
  (let ((*literal* (list object object))
        (*loaded* :unset))
    (uiop:with-temporary-file (:pathname source :type "lisp" :prefix "cl-assay-")
      (with-open-file (out source :direction :output :if-exists :supersede)
        (with-standard-io-syntax
          (let ((*package* (find-package "CL-ASSAY")))
            (print '(in-package "CL-ASSAY") out)
            (print '(setq *loaded* (%literal)) out))))
      (let ((fasl nil) (failure nil)
            (diagnostics (make-string-output-stream)))
        (unwind-protect
             (progn
               ;; Implementations handle errors inside COMPILE-FILE
               ;; themselves and report failure, so the diagnostics are
               ;; captured as text for the message.
               (handler-case
                   (let ((*error-output* diagnostics)
                         (*standard-output* diagnostics))
                     (with-compilation-unit (:override t)
                       (multiple-value-bind (output warnings-p failure-p) (compile-file source)
                         (declare (ignore warnings-p))
                         (setf fasl output failure failure-p))))
                 (error (e) (return-from %compile-and-load-literal (list :compile-error e)))
                 ;; A creation form that refers to its own object is a
                 ;; circular dependency, which MAKE-LOAD-FORM forbids;
                 ;; SBCL 2.6.11 recurses until the stack is exhausted.
                 (storage-condition (e)
                   (return-from %compile-and-load-literal (list :compile-error e))))
               (when (or (null fasl) failure)
                 (return-from %compile-and-load-literal
                   (list :compile-error
                         (make-condition 'simple-error
                                         :format-control "COMPILE-FILE reported failure~@[: ~a~]"
                                         :format-arguments
                                         (list (%first-diagnostic (get-output-stream-string diagnostics)))))))
               (handler-case (load fasl)
                 (error (e) (return-from %compile-and-load-literal (list :load-error e))))
               (list :loaded *loaded*))
          (when (and fasl (probe-file fasl))
            (delete-file fasl)))))))

(defun %first-diagnostic (text)
  "The first few non-blank lines of compiler output, joined, for a message."
  (let ((lines (remove-if (lambda (l) (every (lambda (c) (member c '(#\Space #\; #\Tab))) l))
                          (uiop:split-string text :separator '(#\Newline)))))
    (when lines
      (format nil "~{~a~^ ~}"
              (mapcar (lambda (l) (string-trim '(#\Space #\;) l))
                      (subseq lines 0 (min 6 (length lines))))))))

(define-touchstone :load-form
    (class &key instances (test #'%default-object-test test-given-p))
  "Instances of CLASS survive COMPILE-FILE and LOAD as literals.  INSTANCES is
a generator of instances (self-referencing ones exercise the
initialization form; give a TEST that can compare them).  Each trial
compiles a file holding (LIST x x) as a literal, loads it, and checks that
the result's elements are equivalent to x by TEST and are the same object.
TEST defaults to EQUIVALENT, with EQUALP for structures; a standard class
needs its own TEST.  Each trial compiles and loads a file (about 1.4 ms a
trial on SBCL 2.6.11 here)."
  (:clauses
   (externalizable "COMPILE-FILE accepts an instance as a literal (a MAKE-LOAD-FORM method applies, and its creation form has no circular dependency)."
                   "CLHS 3.2.4.4 and MAKE-LOAD-FORM: there must not be any circular dependencies in creation forms")
   (loads "The compiled file loads without error."
          "CLHS MAKE-LOAD-FORM: the creation and initialization forms are evaluated at load time")
   (equivalent "The loaded object is equivalent to the original (by :TEST)."
               "CLHS MAKE-LOAD-FORM: the creation form should return an object that is equivalent")
   (identity-preserved "An object appearing twice in one file's literals loads as one object."
                       "CLHS 3.2.4.4: the file compiler preserves EQLness of substructures within a file"))
  (%check-subject-class class test test-given-p :load-form)
  (unless (generator-p instances)
    (error "The :LOAD-FORM touchstone needs :INSTANCES, a generator of instances of ~s." class))
  (values
   instances
   (lambda (object)
     (unless (typep object class)
       (error "The :INSTANCES generator gave ~s, which is not of type ~s." object class))
     (destructuring-bind (kind result) (%compile-and-load-literal object)
       (ecase kind
         (:compile-error
          (violate 'externalizable "COMPILE-FILE couldn't dump ~s as a literal: ~a" object (%report result)))
         (:load-error
          (violate 'loads "Loading the compiled literal ~s signalled ~a" object (%report result)))
         (:loaded
          (unless (and (consp result) (= (length result) 2))
            (violate 'loads "The compiled file loaded ~s instead of a two-element list." result))
          (unless (%test-holds-p test (first result) object 'equivalent)
            (violate 'equivalent "~s loaded as ~s." object (first result)))
          (unless (eq (first result) (second result))
            (violate 'identity-preserved "~s, appearing twice in one file, loaded as two objects." object)))))
     t)))

(defun check-load-form (class &rest options)
  "Assay CLASS against the :LOAD-FORM touchstone; see ASSAY."
  (apply #'assay :load-form class options))
