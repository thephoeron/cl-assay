;;;; tests/skeleton.lisp
;;;;
;;;; Step 1: the package loads, and the standard operators the five
;;;; touchstones will rely on behave as the pitch assumes.  Everything
;;;; below is test code only (probes); the library proper starts in step 2.

(in-package #:cl-assay/tests)

(define-test skeleton
  :parent cl-assay/tests)

(define-test package-and-nickname
  :parent skeleton
  (true (find-package "CL-ASSAY"))
  (is eq (find-package "CL-ASSAY") (find-package "ASSAY")))

(define-test dependencies-load
  :parent skeleton
  (dolist (name '("alexandria" "uiop"))
    (true (asdf:component-loaded-p (asdf:find-system name)) "~a is loaded" name)))

;;; ------------------------------------------------------------------
;;; Macro arguments: instrumented argument forms record how often and in
;;; what order an expansion evaluates them.

(defvar *log* '())

(defmacro note (tag value)
  `(progn (push ,tag *log*) ,value))

(defmacro square-bad (x) `(* ,x ,x))

(defmacro square-good (x)
  (let ((g (gensym "X")))
    `(let ((,g ,x)) (* ,g ,g))))

(defmacro pair-backwards (a b)
  (let ((ga (gensym "A")) (gb (gensym "B")))
    `(let* ((,gb ,b) (,ga ,a)) (cons ,ga ,gb))))

(defun run-logged (form)
  "Evaluate FORM (compiled) and return its value and the log, oldest first."
  (let ((*log* '()))
    (values (funcall (compile nil `(lambda () ,form)))
            (reverse *log*))))

(define-test probe-macro-argument-evaluation
  :parent skeleton
  (multiple-value-bind (value log) (run-logged '(square-bad (note :x 3)))
    (is = 9 value)
    (is equal '(:x :x) log "the bad macro evaluates its argument twice"))
  (multiple-value-bind (value log) (run-logged '(square-good (note :x 3)))
    (is = 9 value)
    (is equal '(:x) log))
  (multiple-value-bind (value log) (run-logged '(pair-backwards (note :a 1) (note :b 2)))
    (is equal '(1 . 2) value)
    (is equal '(:b :a) log "evaluation order is visible")))

;;; ------------------------------------------------------------------
;;; Compiler macros.

(defvar *expansions* 0)

(defun cm-square (x) (* x x))
(define-compiler-macro cm-square (&whole form x)
  (incf *expansions*)
  (if (numberp x) (* x x) form))

;; Diverges from its function: the function adds 1, the expansion adds 2.
(defun cm-bad (x) (+ x 1))
(define-compiler-macro cm-bad (x) `(+ ,x 2))

;; Reads its argument from the &WHOLE form, which breaks on FUNCALL forms.
(defun cm-naive (x) (list x))
(define-compiler-macro cm-naive (&whole whole x)
  (declare (ignore x))
  `(list ',(second whole)))

(define-test probe-compiler-macros
  :parent skeleton
  ;; Calling the compiler macro function directly, including on a FUNCALL
  ;; form: CLHS DEFINE-COMPILER-MACRO says the lambda list then
  ;; destructures the CDDR of the form, and its own example does this.
  (is = 9 (funcall (compiler-macro-function 'cm-square) '(cm-square 3) nil))
  (is = 9 (funcall (compiler-macro-function 'cm-square) '(funcall #'cm-square 3) nil))
  (is equal '(cm-square y)
      (funcall (compiler-macro-function 'cm-square) '(cm-square y) nil)
      "declining returns the &WHOLE form")
  ;; The naive compiler macro is right for (cm-naive 1) but not for the
  ;; FUNCALL form, which is the defect law 2 must catch.
  (is equal '(list '1) (funcall (compiler-macro-function 'cm-naive) '(cm-naive 1) nil))
  (isnt equal '(list '1)
        (funcall (compiler-macro-function 'cm-naive) '(funcall #'cm-naive 1) nil))
  ;; Divergence between function and compiled call is observable.  (A
  ;; literal (CM-BAD 3) here would itself be compiled through the
  ;; compiler macro, so the function is reached through APPLY.)
  (is = 4 (apply #'cm-bad '(3)))
  (is = 5 (funcall (compile nil '(lambda () (cm-bad 3))))))

;;; Whether COMPILE applies compiler macros is up to the implementation
;;; (CLHS 3.2.2.1.3).  These record what this implementation does; the
;;; library will need a fallback where the answer is no.
(define-test probe-compile-applies-compiler-macros
  :parent skeleton
  (let ((*expansions* 0))
    (compile nil '(lambda () (cm-square 3)))
    #+sbcl (true (plusp *expansions*) "SBCL applies the compiler macro in COMPILE"))
  (let ((*expansions* 0))
    (compile nil '(lambda () (funcall #'cm-square 3)))
    #+sbcl (true (plusp *expansions*) "SBCL applies it to (FUNCALL #'NAME ...) too"))
  ;; CLHS 3.2.2.1.3: under NOTINLINE the expansion "must not be applied".
  ;; That is the way to get the function's own behaviour from compiled code.
  (is = 4 (funcall (compile nil '(lambda () (declare (notinline cm-bad)) (cm-bad 3))))
      "NOTINLINE: the expansion is not applied")
  (let ((*expansions* 0))
    (compile nil '(lambda () (declare (notinline cm-square)) (cm-square 3)))
    #+sbcl (is = 0 *expansions* "SBCL doesn't even invoke it under NOTINLINE")))

;;; ------------------------------------------------------------------
;;; SETF places.

(defvar *cell* (list 1 2 3))

(defun cell-ref (list i) (nth i list))
(defun (setf cell-ref) (new list i) (setf (nth i list) new))

(define-test probe-setf-expansions
  :parent skeleton
  (multiple-value-bind (temps vals stores store-form access-form)
      (get-setf-expansion '(car x))
    (is = (length temps) (length vals))
    (is = 1 (length stores))
    (true (consp store-form))
    (true access-form))
  (multiple-value-bind (temps vals stores store-form access-form)
      (get-setf-expansion '(cell-ref (note :list *cell*) (note :i 1)))
    (declare (ignore store-form access-form))
    (is = (length temps) (length vals))
    (is = 1 (length stores)))
  ;; Subform evaluation order through a SETF function place.
  (let ((*cell* (list 1 2 3)))
    (multiple-value-bind (value log)
        (run-logged '(setf (cell-ref (note :list *cell*) (note :i 1)) (note :value 20)))
      (is = 20 value "SETF returns the new value")
      (is equal '(:list :i :value) log "subforms left to right, then the value (CLHS 5.1.1.1)")
      (is equal '(1 20 3) *cell*))))

;;; ------------------------------------------------------------------
;;; Printing readably.

(defstruct pt x y)

;; Only a BOA constructor, so #S(...) can't be read back (CLHS 2.4.8.13
;; needs a constructor taking keyword arguments).
(defstruct (boa-pt (:constructor make-boa-pt (x y))) x y)

(defclass blob () ((n :initarg :n :reader blob-n)))
;; Wrong under *PRINT-READABLY*: prints unreadable text instead of
;; signalling PRINT-NOT-READABLE.
(defmethod print-object ((b blob) stream)
  (format stream "<blob ~a>" (blob-n b))
  b)

(defun readable-round-trip (object)
  (with-standard-io-syntax
    (let ((*print-readably* t)
          (*package* (find-package "CL-ASSAY/TESTS")))
      (handler-case (values (read-from-string (prin1-to-string object)) :read)
        (print-not-readable () (values nil :not-readable))
        (error (e) (values e :read-failed))))))

(define-test probe-readable-printing
  :parent skeleton
  (multiple-value-bind (copy status) (readable-round-trip (make-pt :x 1 :y 2))
    (is eq :read status)
    (true (equalp copy (make-pt :x 1 :y 2))))
  ;; Found while writing this probe: SBCL prints a structure with only a
  ;; BOA constructor as #S(...) even under *PRINT-READABLY*, and reading it
  ;; fails.  Exactly the defect the readable-printing touchstone is for.
  (multiple-value-bind (copy status) (readable-round-trip (make-boa-pt 1 2))
    (declare (ignore copy))
    #+sbcl (is eq :read-failed status)
    #-sbcl (isnt eq :read status))
  (multiple-value-bind (copy status) (readable-round-trip (make-instance 'blob :n 1))
    (declare (ignore copy))
    (isnt eq :not-readable status "the bad printer doesn't signal PRINT-NOT-READABLE")))

;;; ------------------------------------------------------------------
;;; Load forms: put an object into a file as a literal (inserted at
;;; macroexpansion time, no #.), COMPILE-FILE, LOAD, compare.

(defclass box ()
  ((a :initarg :a :reader box-a)
   (b :initarg :b :reader box-b)))

(defmethod make-load-form ((x box) &optional env)
  (make-load-form-saving-slots x :environment env))

(defclass leaky-box (box) ())
;; Forgets slot B.
(defmethod make-load-form ((x leaky-box) &optional env)
  (declare (ignore env))
  `(make-instance 'leaky-box :a ',(box-a x)))

(defvar *literal* nil)
(defvar *loaded* nil)
(defmacro the-literal () `',*literal*)

(defun load-form-round-trip (object)
  "Compile a file whose only form stores OBJECT as a literal, load it, and
return the loaded object."
  (let ((*literal* object)
        (*loaded* nil))
    (uiop:with-temporary-file (:pathname source :type "lisp" :keep nil)
      (with-open-file (out source :direction :output :if-exists :supersede)
        (with-standard-io-syntax
          (let ((*package* (find-package "CL-ASSAY/TESTS")))
            (print '(in-package "CL-ASSAY/TESTS") out)
            (print '(setf *loaded* (the-literal)) out))))
      (let ((fasl (let ((*error-output* (make-broadcast-stream))
                        (*standard-output* (make-broadcast-stream)))
                    (compile-file source))))
        (unwind-protect (load fasl)
          (when fasl (delete-file fasl)))))
    *loaded*))

(define-test probe-load-forms
  :parent skeleton
  (let* ((box (make-instance 'box :a 1 :b '(2 3)))
         (copy (load-form-round-trip box)))
    (true (typep copy 'box))
    (isnt eq box copy "a new object was built by the fasl")
    (is = 1 (box-a copy))
    (is equal '(2 3) (box-b copy)))
  (let ((copy (load-form-round-trip (make-instance 'leaky-box :a 1 :b 2))))
    (is = 1 (box-a copy))
    (false (slot-boundp copy 'b) "the leaky load form lost slot B")))
