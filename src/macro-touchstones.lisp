;;;; src/macro-touchstones.lisp — the first two touchstones: macro
;;;; arguments and compiler macros.

(in-package #:cl-assay)

;;; ------------------------------------------------------------------
;;; Shared helpers

(defun %compile-quietly (lambda-form)
  "COMPILE LAMBDA-FORM in a fresh compilation unit, discarding diagnostics."
  (let ((*error-output* (make-broadcast-stream)))
    (with-compilation-unit (:override t)
      (compile nil lambda-form))))

(defun %outcome (thunk)
  "Call THUNK.  Return (:VALUES . list-of-values) or (:ERROR . condition)."
  (handler-case (cons :values (multiple-value-list (funcall thunk)))
    (clause-violation (e) (error e))    ; a violation found inside, not an outcome
    (error (e) (cons :error e))))

(defun %same-outcome-p (a b test)
  "Both returned values agreeing under TEST, value by value, or both
signalled an error."
  (if (eq (car a) :values)
      (and (eq (car b) :values)
           (= (length (cdr a)) (length (cdr b)))
           (every test (cdr a) (cdr b)))
      (eq (car b) :error)))

(defun %describe-outcome (outcome)
  (if (eq (car outcome) :values)
      (format nil "~:[no values~;~:*~{~s~^, ~}~]" (cdr outcome))
      (format nil "an error (~a: ~a)" (type-of (cdr outcome))
              (handler-case (princ-to-string (cdr outcome)) (error () "?")))))

(defun %copy-datum (x)
  "A fresh copy of the conses, vectors and strings in X, so a destructive
function can't change an input another path will use.  Other objects are
shared."
  (typecase x
    (cons (cons (%copy-datum (car x)) (%copy-datum (cdr x))))
    (string (copy-seq x))
    ((and vector (not bit-vector)) (map (type-of x) #'%copy-datum x))
    (bit-vector (copy-seq x))
    (t x)))

;;; ------------------------------------------------------------------
;;; Touchstone 1: macro arguments

(defparameter *violation-clauses*
  '((:not-evaluated . once) (:evaluated-n-times . once)
    (:out-of-order . left-to-right) (:evaluated-at-expansion . not-at-expansion)))

(define-touchstone :macro-arguments
    (macro &key lambda-list evaluated generators (once t) (left-to-right t)
           (at-expansion :forbid) (evaluator :compile) (errors :fail) (capture t))
  "Evaluated arguments of a macro are evaluated as its documentation says:
once each, left to right, and not while the call is being expanded.
LAMBDA-LIST is the macro's lambda list (CLHS 3.4.4), which shapes the
generated calls; EVALUATED names the parameters documented as evaluated;
GENERATORS (a plist) gives generators for values or forms by parameter.
ONCE, LEFT-TO-RIGHT and AT-EXPANSION are passed to CHECK-EVALUATIONS.
ERRORS is :FAIL (an error from a generated call fails the assay) or
:DISCARD (skips that input).  With CAPTURE, variable capture of &BODY
forms is checked once and reported as warnings."
  (:clauses
   (once "Each evaluated argument is evaluated exactly once (at most once with :ONCE :AT-MOST)."
         "convention: the macro's documentation")
   (left-to-right "Evaluated arguments are evaluated in the order they appear in the call."
                  "convention; CLHS 3.1.2.1.2.3 requires it of function forms")
   (not-at-expansion "No evaluated argument is evaluated while the call is macroexpanded or compiled."
                     "convention: an argument is code for run time")
   (runs "Generated calls expand and run without signalling an error."
         "precondition of the assay; use :ERRORS :DISCARD or narrower generators to relax it"))
  (unless (and (symbolp macro) (macro-function macro))
    (error "~s does not name a macro." macro))
  (unless lambda-list
    (error "The :MACRO-ARGUMENTS touchstone needs :LAMBDA-LIST, the macro's lambda list."))
  (dolist (name evaluated)
    (unless (member name (lambda-list-parameters lambda-list))
      (error "~s, listed in :EVALUATED, is not a parameter of ~s." name lambda-list)))
  (values
   (call-generator macro lambda-list :evaluated evaluated :generators generators)
   (lambda (plan)
     (multiple-value-bind (values log error)
         (run-call (call-plan-form plan) :evaluator evaluator)
       (declare (ignore values))
       (when error
         (ecase errors
           (:fail (violate 'runs "The call signalled ~a: ~a" (type-of error)
                           (handler-case (princ-to-string error) (error () "?"))))
           (:discard (discard))))
       (let ((violations (check-evaluations log (call-plan-tags plan)
                                            :once once :left-to-right left-to-right
                                            :at-expansion at-expansion)))
         (when violations
           (apply #'violate (cdr (assoc (first (first violations)) *violation-clauses*))
                  "~{~a~^ ~}" (list (mapcar #'describe-violation violations))))
         t)))
   (when capture
     (capture-warnings macro lambda-list :evaluated evaluated :generators generators))))

(defun check-macro (macro &rest options)
  "Assay MACRO against the :MACRO-ARGUMENTS touchstone; see ASSAY."
  (apply #'assay :macro-arguments macro options))

;;; Variable capture

(defun %lambda-list-variables (lambda-list)
  "The variables a lambda list binds, approximately: every non-keyword
symbol in it that isn't a lambda list keyword."
  (let ((out '()))
    (labels ((walk (x)
               (cond ((null x))
                     ((symbolp x)
                      (unless (or (member x lambda-list-keywords) (keywordp x))
                        (push x out)))
                     ((consp x) (walk (car x)) (walk (cdr x))))))
      (walk lambda-list))
    out))

(defun %expansion-bindings (form)
  "Variables and function names bound anywhere in FORM by the common binding
operators, as two lists.  A syntactic walk without macroexpansion, so
bindings made by macros inside FORM are missed."
  (let ((variables '()) (functions '()))
    (labels ((walk (x)
               (when (consp x)
                 (case (car x)
                   (quote (return-from walk))
                   ((let let*)
                    (when (listp (second x))
                      (dolist (b (second x))
                        (push (if (consp b) (first b) b) variables))))
                   ((multiple-value-bind destructuring-bind lambda)
                    (setf variables (append (%lambda-list-variables (second x)) variables)))
                   ((do do*)
                    (when (listp (second x))
                      (dolist (b (second x))
                        (push (if (consp b) (first b) b) variables))))
                   ((dolist dotimes)
                    (when (consp (second x)) (push (first (second x)) variables)))
                   ((flet labels macrolet)
                    (when (listp (second x))
                      (dolist (b (second x))
                        (when (consp b) (push (first b) functions))))))
                 (loop for tail on x
                       do (walk (car tail))
                       while (consp (cdr tail))))))
      (walk form))
    (values (remove-duplicates variables) (remove-duplicates functions))))

(defun %capturable-p (symbol call-arguments)
  "Could a binding of SYMBOL in an expansion capture a caller's variable?
Interned, not a keyword, not in CL (whose symbols callers can't rebind
freely anyway), not a constant, and not one of the caller's own arguments."
  (and (symbolp symbol)
       (symbol-package symbol)
       (not (keywordp symbol))
       (not (eq (symbol-package symbol) (find-package "COMMON-LISP")))
       (not (constantp symbol))
       (not (%tree-member symbol call-arguments))))

(defun %tree-member (item tree)
  (cond ((eq item tree) t)
        ((consp tree) (or (%tree-member item (car tree)) (%tree-member item (cdr tree))))
        (t nil)))

(defun capture-warnings (macro lambda-list &key evaluated generators (tries 50))
  "Check whether forms passed in MACRO's &BODY parameters can see variables
bound by its expansion instead of the caller's.  Returns a list of warning
strings: one per captured variable (found by running a call whose body
reports which binding it sees), and one per function name bound in the
expansion that a body might call (not run; a heuristic)."
  (let ((bodies (body-parameters lambda-list)))
    (unless bodies (return-from capture-warnings '()))
    (let* ((probe (list 'capture-probe))  ; a unique placeholder form
           (generator (call-generator macro lambda-list
                                      :evaluated (set-difference evaluated bodies)
                                      :generators (append (loop for b in bodies
                                                                append (list b (cl-assay/gen:constant probe)))
                                                          generators)))
           (plan (find-if (lambda (plan)
                            (every (lambda (b) (consp (cdr (assoc b (call-plan-arguments plan)))))
                                   bodies))
                          (generate-sample generator :count tries :seed 0 :size 20))))
      (unless plan
        (return-from capture-warnings
          (list (format nil "Variable capture not checked: no generated call of ~s had a body." macro))))
      (let* ((form (call-plan-form plan))
             (arguments (subst nil probe (rest form) :test #'eq))
             (expansion (handler-case (macroexpand-1 form)
                          (error (e)
                            (return-from capture-warnings
                              (list (format nil "Variable capture not checked: expanding ~s signalled ~a."
                                            macro (type-of e))))))))
        (multiple-value-bind (variables functions) (%expansion-bindings expansion)
          (append
           (loop for v in variables
                 when (%capturable-p v arguments)
                   append (let* ((sentinel (make-symbol "OUTER"))
                                 (report `(%record (if (eq ,v ',sentinel) :outer :inner)))
                                 (call (subst report probe form :test #'eq)))
                            (multiple-value-bind (values log error)
                                (run-call `(let ((,v ',sentinel))
                                             (declare (ignorable ,v))
                                             ,call))
                              (declare (ignore values))
                              (cond (error
                                     (list (format nil "Couldn't check capture of ~s by ~s: ~a."
                                                   v macro (type-of error))))
                                    ((find :inner log :key #'car)
                                     (list (format nil "Variable capture: a body form passed to ~s sees ~
                                                        the expansion's binding of ~s, not the caller's."
                                                   macro v)))))))
           (loop for f in functions
                 when (%capturable-p f arguments)
                   collect (format nil "Possible capture: the expansion of ~s binds the function ~
                                        name ~s; body forms calling ~s may get the macro's (not checked)."
                                   macro f f))))))))

;;; ------------------------------------------------------------------
;;; Touchstone 2: compiler macros

(define-touchstone :compiler-macro
    (name &key arguments (test #'equivalent) (copy #'%copy-datum) (check-evaluation t))
  "A compiler macro agrees with its function.  ARGUMENTS is a generator of
argument lists; results are compared with TEST (default EQUIVALENT) value
by value (an error on both sides also agrees).  COPY copies each argument list before use (by
default the conses, vectors and strings), so destructive functions don't
spoil later comparisons.  Each input is run through the function itself
and through: the compiler macro function called directly, on the plain form
and on the (FUNCALL #'NAME ...) form; compiled calls with literal and with
variable arguments; and (with CHECK-EVALUATION) a direct expansion with
instrumented argument forms, which must evaluate each once, left to right,
not during expansion, and agree in value."
  (:clauses
   (direct-expansion "Expanding (NAME 'arg ...) with the compiler macro function gives the function's result."
                     "CLHS 3.2.2.1.1: compiler macros are optimization advice the implementation may ignore")
   (funcall-form "Expanding (FUNCALL #'NAME 'arg ...) gives the function's result."
                 "CLHS 3.2.2.1.1 and DEFINE-COMPILER-MACRO: the form may be a FUNCALL form")
   (compiled-call "A compiled call with literal arguments gives the function's result."
                  "CLHS 3.2.2.1.1")
   (compiled-call-with-variables "A compiled call with arguments in variables gives the function's result."
                                 "CLHS 3.2.2.1.1")
   (non-constant-arguments "An expansion of a call with non-constant argument forms gives the function's result."
                           "CLHS 3.2.2.1.1")
   (argument-evaluation "Argument forms are evaluated once each, left to right, at run time, as in a function form."
                        "CLHS 3.1.2.1.2.3 with 3.2.2.1.1")
   (form-unmodified "The compiler macro function doesn't modify the form it is given."
                    "CLHS 3.2.2.1.1: the consequences are undefined if it does"))
  (unless (and (or (symbolp name) (and (consp name) (eq (first name) 'setf)))
               (compiler-macro-function name))
    (error "~s has no compiler macro." name))
  (unless (fboundp name)
    (error "~s has a compiler macro but no function to compare it with." name))
  (unless (generator-p arguments)
    (error "The :COMPILER-MACRO touchstone needs :ARGUMENTS, a generator of argument lists."))
  (let ((cmf (compiler-macro-function name))
        (function (fdefinition name)))
    (labels ((quoted (args) (mapcar (lambda (a) `',a) (funcall copy args)))
             (expand (form)
               (let ((copy (copy-tree form)))
                 (prog1 (funcall cmf form nil)
                   (unless (equal form copy)
                     (violate 'form-unmodified "The compiler macro function modified its form ~s." copy)))))
             (run-compiled (form) (funcall (%compile-quietly `(lambda () ,form))))
             (agree (clause reference outcome what args)
               (unless (%same-outcome-p reference outcome test)
                 (violate clause "~a gave ~a; the function gave ~a, for arguments ~s."
                          what (%describe-outcome outcome) (%describe-outcome reference) args))))
      (values
       arguments
       (lambda (args)
         (let ((reference (%outcome (lambda () (apply function (funcall copy args))))))
           (agree 'direct-expansion reference
                  (%outcome (lambda () (run-compiled (expand `(,name ,@(quoted args))))))
                  "The direct expansion" args)
           (agree 'funcall-form reference
                  (%outcome (lambda () (run-compiled (expand `(funcall #',name ,@(quoted args))))))
                  "The expansion of the FUNCALL form" args)
           (agree 'compiled-call reference
                  (%outcome (lambda () (run-compiled `(,name ,@(quoted args)))))
                  "A compiled call" args)
           (agree 'compiled-call-with-variables reference
                  (%outcome (lambda ()
                              (let ((vars (loop repeat (length args) collect (gensym "ARG"))))
                                (apply (%compile-quietly `(lambda ,vars (,name ,@vars)))
                                       (funcall copy args)))))
                  "A compiled call with variable arguments" args)
           (when check-evaluation
             (let* ((tags (loop for i from 0 below (length args) collect i))
                    (forms (mapcar #'instrument-form tags (funcall copy args))))
               (multiple-value-bind (values log error)
                   (run-call `(,name ,@forms) :expand #'expand)
                 (when (typep error 'clause-violation) (error error))
                 (agree 'non-constant-arguments reference
                        (if error (cons :error error) (cons :values values))
                        "The expansion with non-constant argument forms" args)
                 (let ((violations (check-evaluations log tags)))
                   (when violations
                     (violate 'argument-evaluation "~{~a~^ ~} (Arguments are numbered from 0.)"
                              (mapcar #'describe-violation violations)))))))
           t))))))

(defun check-compiler-macro (name &rest options)
  "Assay the compiler macro of NAME against the :COMPILER-MACRO touchstone;
see ASSAY."
  (apply #'assay :compiler-macro name options))
