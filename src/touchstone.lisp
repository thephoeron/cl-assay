;;;; src/touchstone.lisp — touchstones and assays.
;;;;
;;;; A touchstone is a named contract: a list of clauses, each with the
;;;; source of its requirement (a CLHS section, or "convention" when the
;;;; standard leaves it to the subject's documentation), and a function that
;;;; turns a subject and options into a generator and a property.  ASSAY
;;;; runs one against a subject and returns a hallmark or a counterexample.

(in-package #:cl-assay)

(defstruct (touchstone (:constructor %make-touchstone) (:copier nil))
  "A named contract.  CLAUSES is a list of (NAME DESCRIPTION SOURCE).
FUNCTION takes the subject and the touchstone's own keyword options and
returns a generator, a property, and optionally a list of warnings."
  (name nil :read-only t)
  (documentation nil)
  (clauses '())
  (defaults '())
  (function nil :type function))

(defmethod print-object ((touchstone touchstone) stream)
  (print-unreadable-object (touchstone stream :type t)
    (format stream "~s, ~d clause~:p" (touchstone-name touchstone)
            (length (touchstone-clauses touchstone)))))

(defvar *touchstones* (make-hash-table :test 'eq)
  "Touchstones by name.")

(defun find-touchstone (name &optional (errorp t))
  "The touchstone named NAME (a symbol), or a touchstone given as itself."
  (cond ((touchstone-p name) name)
        ((gethash name *touchstones*))
        (errorp (error "No touchstone named ~s.  Known: ~{~s~^, ~}." name (list-touchstones)))
        (t nil)))

(defun list-touchstones ()
  "The names of all defined touchstones, sorted."
  (sort (loop for k being the hash-keys of *touchstones* collect k)
        #'string< :key #'symbol-name))

(defmacro define-touchstone (name (subject &rest options) &body body)
  "Define the touchstone NAME.  SUBJECT and OPTIONS form the lambda list of
its function (OPTIONS normally starts with &KEY).  BODY may start with a
documentation string, a (:CLAUSES (name description source) ...) form and a
(:DEFAULTS option value ...) form of default runner options (such as
:TRIALS for a touchstone whose trials are slow); the rest is evaluated to
return a generator, a property (a function of one generated input that
calls VIOLATE with a clause name to fail), and optionally a list of warning
strings."
  (let* ((doc (when (and (stringp (first body)) (rest body)) (pop body)))
         (clauses (when (and (consp (first body)) (eq (first (first body)) :clauses))
                    (rest (pop body))))
         (defaults (when (and (consp (first body)) (eq (first (first body)) :defaults))
                     (rest (pop body)))))
    `(progn
       (setf (gethash ',name *touchstones*)
             (%make-touchstone :name ',name :documentation ,doc :clauses ',clauses
                               :defaults ',defaults
                               :function (lambda (,subject ,@options) ,@body)))
       ',name)))

(defparameter *runner-options* '(:trials :seed :max-size :max-shrinks :max-discards)
  "ASSAY options passed to CHECK-PROPERTY rather than to the touchstone.")

(defun assay (touchstone subject &rest options)
  "Assay SUBJECT against TOUCHSTONE (a name or a touchstone object).
OPTIONS are the touchstone's own keyword options plus :TRIALS, :SEED,
:MAX-SIZE, :MAX-SHRINKS and :MAX-DISCARDS, which go to CHECK-PROPERTY
(overriding the touchstone's own defaults).  Returns a HALLMARK or a
COUNTEREXAMPLE."
  (let* ((stone (find-touchstone touchstone))
         (runner (append (loop for (k v) on options by #'cddr
                               when (member k *runner-options*) append (list k v))
                         (touchstone-defaults stone)))
         (own (loop for (k v) on options by #'cddr
                    unless (member k *runner-options*) append (list k v))))
    (multiple-value-bind (generator property warnings)
        (apply (touchstone-function stone) subject own)
      (apply #'check-property generator property
             :touchstone (touchstone-name stone) :subject subject :warnings warnings
             runner))))

(defun describe-touchstone (touchstone &optional (stream *standard-output*))
  "Print TOUCHSTONE's documentation and clauses."
  (let ((stone (find-touchstone touchstone)))
    (format stream "~&Touchstone ~s~%~@[~a~%~]" (touchstone-name stone)
            (touchstone-documentation stone))
    (loop for (name description source) in (touchstone-clauses stone)
          do (format stream "~&  ~(~a~): ~a [~a]~%" name description source))
    stone))
