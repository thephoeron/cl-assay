;;;; src/instrument.lisp — instrumented forms, macro-call templates, and
;;;; evaluation-order checks.
;;;;
;;;; An instrumented form records a tag in an evaluation log each time it is
;;;; evaluated, then returns its value.  A macro call is filled in from the
;;;; macro's own lambda list (CLHS 3.4.4), with an instrumented form in each
;;;; position the macro's documentation says is evaluated, so running the
;;;; expansion shows how often, in what order and in which phase
;;;; (macroexpansion or run time) each argument was evaluated.

(in-package #:cl-assay)

;;; ------------------------------------------------------------------
;;; The evaluation log

(defvar *evaluation-log* nil
  "While instrumented code runs: a box (a cons whose car is a list) of
(TAG . PHASE) entries, newest first.  NIL outside a recording, in which case
instrumented forms record nothing.")

(defvar *evaluation-phase* :run
  "The phase recorded with each evaluation: :EXPANSION while a call is being
macroexpanded and compiled, :RUN while its compiled code runs.")

(defun %record (tag)
  "Called by instrumented forms."
  (when *evaluation-log*
    (push (cons tag *evaluation-phase*) (car *evaluation-log*)))
  (values))

(defmacro with-evaluation-log ((&optional (var (gensym "LOG"))) &body body)
  "Run BODY recording evaluations of instrumented forms; VAR, if given, is
bound to a function returning the entries so far, oldest first, as (TAG .
PHASE) conses.  Returns the values of BODY."
  (let ((box (gensym "BOX")))
    `(let* ((,box (list '()))
            (*evaluation-log* ,box))
       (flet ((,var () (reverse (car ,box))))
         (declare (ignorable #',var))
         ,@body))))

(defun instrument-form (tag value)
  "A form that records TAG when evaluated and returns VALUE (quoted, so any
object will do)."
  `(progn (%record ',tag) ',value))

(defun run-call (form &key (evaluator :compile) expand)
  "Expand and run FORM, recording evaluations.  With EVALUATOR :COMPILE (the
default) the form is compiled (phase :EXPANSION) and then called (phase
:RUN); with :EVAL it is given to EVAL, and every evaluation is recorded as
:RUN, because EVAL may expand and run interleaved.  Returns the list of the
form's values, the log (oldest first), and the error signalled, if any.
EXPAND, if given, is a function applied to FORM first, in the :EXPANSION
phase and inside the log, to expand it explicitly (for example by calling a
compiler macro function directly)."
  (with-evaluation-log (entries)
    (handler-case
        (let ((values
                (progn
                  (when expand
                    (setf form (let ((*evaluation-phase* :expansion))
                                 (funcall expand form))))
                 (ecase evaluator
                  (:compile
                   (let ((function (let ((*evaluation-phase* :expansion)
                                         (*error-output* (make-broadcast-stream)))
                                     ;; A fresh compilation unit, so warnings
                                     ;; about the generated call are neither
                                     ;; printed nor deferred to the caller's.
                                     (with-compilation-unit (:override t)
                                       (compile nil `(lambda () ,form))))))
                     (let ((*evaluation-phase* :run))
                       (multiple-value-list (funcall function)))))
                  (:eval
                   (let ((*evaluation-phase* :run))
                     (multiple-value-list (eval form))))))))
          (values values (entries) nil))
      (error (e) (values nil (entries) e)))))

;;; ------------------------------------------------------------------
;;; Evaluation-order checks

(defun check-evaluations (log expected &key (once t) (left-to-right t)
                                            (at-expansion :forbid))
  "Compare LOG, a list of (TAG . PHASE) entries oldest first, with EXPECTED,
the tags of the instrumented forms in the order they appear in the call.
Return a list of violations, empty if none:

  (:NOT-EVALUATED tag)          ONCE is true and TAG was never evaluated
  (:EVALUATED-N-TIMES tag n)    ONCE is true and TAG was evaluated N > 1 times
  (:OUT-OF-ORDER expected actual)  LEFT-TO-RIGHT is true and the first
                                evaluations of the tags, in order, are ACTUAL
  (:EVALUATED-AT-EXPANSION tag) AT-EXPANSION is :FORBID and TAG was evaluated
                                while the call was being expanded

ONCE may also be :AT-MOST (zero or one evaluation each) or a list of the
tags to check; LEFT-TO-RIGHT considers only the tags that were evaluated.
Entries whose tag is not in EXPECTED are ignored."
  (let ((violations '())
        (run (remove :expansion log :key #'cdr)))
    (when (eq at-expansion :forbid)
      (dolist (tag (remove-duplicates
                    (mapcar #'car (remove-if-not (lambda (e) (eq (cdr e) :expansion)) log))
                    :test #'equal :from-end t))
        (when (member tag expected :test #'equal)
          (push (list :evaluated-at-expansion tag) violations))))
    (when once
      (dolist (tag (if (listp once) once expected))
        (let ((n (count tag log :key #'car :test #'equal)))
          (cond ((and (zerop n) (not (eq once :at-most)))
                 (push (list :not-evaluated tag) violations))
                ((> n 1)
                 (push (list :evaluated-n-times tag n) violations))))))
    (when left-to-right
      (let* ((firsts (remove-duplicates (mapcar #'car run) :test #'equal :from-end t))
             (actual (remove-if-not (lambda (tag) (member tag expected :test #'equal)) firsts))
             (wanted (remove-if-not (lambda (tag) (member tag actual :test #'equal)) expected)))
        (unless (equal actual wanted)
          (push (list :out-of-order wanted actual) violations))))
    (nreverse violations)))

(defun describe-violation (violation)
  "A sentence describing one violation from CHECK-EVALUATIONS."
  (destructuring-bind (kind &rest args) violation
    (ecase kind
      (:not-evaluated (format nil "~s was never evaluated." (first args)))
      (:evaluated-n-times (format nil "~s was evaluated ~d times." (first args) (second args)))
      (:out-of-order (format nil "Arguments were evaluated in the order ~s, not ~s."
                             (second args) (first args)))
      (:evaluated-at-expansion
       (format nil "~s was evaluated while the call was being expanded." (first args))))))

;;; ------------------------------------------------------------------
;;; Macro lambda lists (CLHS 3.4.4)

(defparameter *lambda-list-keywords-ignored* '(&whole &environment)
  "Lambda list keywords that take no part of the call form.")

(defun %parse-macro-lambda-list (lambda-list)
  "Parse a macro lambda list into a list of parameter descriptions:
 (:REQUIRED var-or-pattern)
 (:OPTIONAL var-or-pattern)
 (:REST var)             (&rest, &body, or a dotted tail)
 (:KEY keyword var-or-pattern)
&whole, &environment, &aux and &allow-other-keys take no part in a call
and are dropped.  A var-or-pattern is a symbol or a parsed sublist."
  (let ((params '())
        (state :required)
        (rest lambda-list))
    (flet ((pattern (x) (if (consp x) (list :pattern (%parse-macro-lambda-list x)) x)))
      (loop
        (cond ((null rest) (return))
              ((atom rest)              ; dotted tail
               (push (list :rest rest) params)
               (return)))
        (let ((item (pop rest)))
          (cond ((member item *lambda-list-keywords-ignored*)
                 (pop rest))           ; skip the variable after it
                ((eq item '&optional) (setf state :optional))
                ((member item '(&rest &body))
                 (push (list :rest (let ((v (pop rest))) (if (consp v) (pattern v) v))) params))
                ((eq item '&key) (setf state :key))
                ((eq item '&allow-other-keys))
                ((eq item '&aux) (setf state :aux))
                ((eq state :aux))
                ((eq state :required) (push (list :required (pattern item)) params))
                ((eq state :optional)
                 (push (list :optional (pattern (if (consp item) (first item) item))) params))
                ((eq state :key)
                 (let* ((spec (if (consp item) (first item) item))
                        (keyword (if (consp spec)
                                     (first spec)
                                     (intern (symbol-name spec) "KEYWORD")))
                        (var (if (consp spec) (second spec) spec)))
                   (push (list :key keyword (pattern var)) params))))))
      (nreverse params))))

(defun %pattern-p (x) (and (consp x) (eq (first x) :pattern)))

(defun lambda-list-parameters (lambda-list)
  "The names of the parameters in the macro lambda list LAMBDA-LIST that
take part of a call, in order, including those inside destructuring
patterns."
  (labels ((walk (params)
             (loop for p in params
                   for var = (car (last p))
                   append (if (%pattern-p var) (walk (second var)) (list var)))))
    (walk (%parse-macro-lambda-list lambda-list))))

;;; ------------------------------------------------------------------
;;; Generating calls

(defstruct (call-plan (:copier nil))
  "A generated macro call: the FORM, the TAGS of its instrumented forms in
the order they appear in the form, and ARGUMENTS, an alist from parameter
name to what was supplied for it (a value for an evaluated parameter, a
list of values for an evaluated &rest parameter, otherwise the form or
forms placed there; parameters left out are absent).  VALUES lists the
values of the instrumented forms, in the order of TAGS.  When the plan was
generated with :REFERENCE true, its forms fetch these values at run time
with (%ARGUMENT i) instead of quoting them, so the evaluator must bind
*ARGUMENTS* to a vector of them (see WITH-ARGUMENTS)."
  form
  (tags '())
  (arguments '())
  (values '()))

(defstruct (shown (:constructor shown (tag value)))
  "How an instrumented argument is displayed in reports."
  tag value)

(defmethod print-object ((x shown) stream)
  (format stream "<~a ~s>" (shown-tag x) (shown-value x)))

(defun %instrumented-tag (form)
  "If FORM is an instrumented form, its tag."
  (and (consp form) (eq (first form) 'progn)
       (consp (second form)) (eq (first (second form)) '%record)
       (consp (second (second form))) (eq (first (second (second form))) 'quote)
       (values (second (second (second form))) t)))

(defun display-form (form &optional values)
  "FORM with each instrumented subform replaced by a <TAG VALUE> marker, for
reports.  VALUES (a vector) supplies the values of reference forms."
  (cond ((atom form) form)
        ((%instrumented-tag form)
         (let ((inner (third form)))
           (shown (%instrumented-tag form)
                  (cond ((and (consp inner) (eq (first inner) 'quote)) (second inner))
                        ((and (consp inner) (eq (first inner) '%argument) values)
                         (svref values (second inner)))
                        (t inner)))))
        (t (cons (display-form (car form) values)
                 (if (listp (cdr form))
                     (mapcar (lambda (x) (display-form x values)) (cdr form))
                     (cdr form))))))

(defmethod print-object ((plan call-plan) stream)
  (if *print-readably*
      (call-next-method)
      (print-unreadable-object (plan stream :type t)
        (format stream "~s" (display-form (call-plan-form plan)
                                          (coerce (call-plan-values plan) 'simple-vector))))))

(defun %permute (list source)
  "LIST in an order drawn from SOURCE; choice 0 at every step keeps the
original order."
  (let ((pool (copy-list list))
        (out '()))
    (loop while pool
          do (let ((x (nth (draw source (length pool)) pool)))
               (setf pool (remove x pool :count 1 :test #'eq))
               (push x out)))
    (nreverse out)))

(defvar *arguments* #()
  "The values instrumented reference forms return: (%ARGUMENT i) is element I.")

(defun %argument (index)
  (svref *arguments* index))

(defmacro with-arguments ((values &key (copy '#'identity)) &body body)
  "Run BODY with the reference forms of a :REFERENCE call plan returning the
elements of VALUES (a list), each passed through COPY first."
  `(let ((*arguments* (map 'simple-vector ,copy ,values)))
     ,@body))

(defun instrument-reference (tag index)
  "A form that records TAG when evaluated and returns element INDEX of
*ARGUMENTS*.  Unlike INSTRUMENT-FORM it returns a run-time object, not a
literal, so code may modify it (modifying a literal object has undefined
consequences, CLHS 3.7.1)."
  `(progn (%record ',tag) (%argument ,index)))

(defun call-generator (operator lambda-list &key evaluated generators reference)
  "A generator of CALL-PLANs for calls to OPERATOR (a macro name), shaped by
the macro lambda list LAMBDA-LIST.

EVALUATED lists the parameters the macro documents as evaluated: each gets
an instrumented form whose tag is the parameter name (for an &rest or &body
parameter, each element gets (NAME I)).  GENERATORS is a plist from
parameter name to a generator: for an evaluated parameter it generates the
value the form returns, otherwise the form itself; for an &rest parameter
it generates one element.  Evaluated parameters default to (GEN:ANY :DEPTH
1) and others to symbols.

&optional parameters and keys are each included or not (choice 0 leaves
them out, but an optional is always included when a later one is); keys
appear in a drawn order (choice 0: lambda-list order); &rest parameters
get a list of elements, unless the lambda list also has &key, in which case
the rest list is the keyword arguments.  So a shrunk call has as few
arguments as the failure allows.

With REFERENCE, instrumented forms are made by INSTRUMENT-REFERENCE, so
the plan must be run inside WITH-ARGUMENTS on its CALL-PLAN-VALUES."
  (let ((params (%parse-macro-lambda-list lambda-list))
        (default-value (cl-assay/gen:any :depth 1))
        (default-form (cl-assay/gen:symbol)))
    (make-generator
     (lambda (source size)
       (let ((tags '()) (arguments '()) (argument-values '()))
         (labels ((generator-for (name)
                    (or (getf generators name)
                        (if (member name evaluated) default-value default-form)))
                  (one (name &optional (tag name))
                    ;; One argument form for parameter NAME.
                    (let ((x (generate (generator-for name) source size)))
                      (cond ((member name evaluated)
                             (push tag tags)
                             (push x argument-values)
                             (values (if reference
                                         (instrument-reference tag (1- (length argument-values)))
                                         (instrument-form tag x))
                                     x))
                            (t (values x x)))))
                  (fill-var (var)
                    ;; VAR is a symbol or a (:PATTERN params) sublist.
                    (if (%pattern-p var)
                        (fill-params (second var))
                        (multiple-value-bind (form record) (one var)
                          (push (cons var record) arguments)
                          form)))
                  (fill-params (params)
                    (let ((out '())
                          (optional (remove :optional params :key #'first :test-not #'eq))
                          (keys (remove :key params :key #'first :test-not #'eq)))
                      ;; How many optionals are supplied: a prefix of them.
                      (let ((n-optional (if optional (draw source (1+ (length optional))) 0)))
                        (dolist (p params)
                          (ecase (first p)
                            (:required (push (fill-var (second p)) out))
                            (:optional
                             (when (plusp n-optional)
                               (decf n-optional)
                               (push (fill-var (second p)) out)))
                            (:rest
                             ;; With &key as well, the rest list is the
                             ;; keyword arguments, generated below.
                             (let ((var (second p)))
                               (cond
                                 (keys (push (cons var :keys) arguments))
                                 ((%pattern-p var)
                                   (dolist (x (fill-params (second var))) (push x out)))
                                 (t
                                   (let ((records '()))
                                     (loop for i from 0
                                           while (/= 0 (draw source (1+ (max 1 (floor size 8)))))
                                           do (multiple-value-bind (form record) (one var (list var i))
                                                (push record records)
                                                (push form out)))
                                     (push (cons var (nreverse records)) arguments))))))
                            (:key nil))))
                      ;; Keys: each included or not, then a drawn order.
                      (let ((included (remove-if-not (lambda (p) (declare (ignore p)) (/= 0 (draw source 2)))
                                                     keys)))
                        (dolist (p (%permute included source))
                          (push (second p) out)
                          (push (fill-var (third p)) out)))
                      (nreverse out))))
           (let ((args (fill-params params)))
             (make-call-plan :form (cons operator args)
                             :tags (nreverse tags)
                             :arguments (nreverse arguments)
                             :values (reverse argument-values))))))
     :name (format nil "call to ~s" operator))))

(defun body-parameters (lambda-list)
  "The names of the parameters introduced by &BODY in the macro lambda list
LAMBDA-LIST, at any level."
  (let ((out '()))
    (labels ((walk (list)
               (loop for tail on list
                     do (let ((item (car tail)))
                          (cond ((and (eq item '&body) (consp (cdr tail)) (symbolp (cadr tail)))
                                 (push (cadr tail) out))
                                ((consp item) (walk item))))
                     while (consp (cdr tail)))))
      (walk lambda-list))
    (nreverse out)))
