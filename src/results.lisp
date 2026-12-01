;;;; src/results.lisp — hallmarks and counterexamples.

(in-package #:cl-assay)

;;; Conditions a property uses to discard an input or report a violated
;;; clause.

(define-condition discard-input (condition) ()
  (:documentation "Signalled by DISCARD: the property doesn't apply to this
input, which is neither a pass nor a failure."))

(defun discard ()
  "Call inside a property to discard the current input, as when it doesn't
meet a precondition.  Discarded inputs don't count as trials."
  (signal 'discard-input)
  (error "DISCARD called outside a property."))

(define-condition clause-violation (error)
  ((clause :initarg :clause :reader violation-clause)
   (message :initarg :message :reader violation-message))
  (:report (lambda (c s) (format s "~a" (violation-message c))))
  (:documentation "Signalled by VIOLATE: the input breaks the named clause
of a touchstone."))

(defun violate (clause control &rest arguments)
  "Fail the current input for CLAUSE (a symbol naming a touchstone clause),
with a message made by FORMAT from CONTROL and ARGUMENTS."
  (error 'clause-violation :clause clause
                           :message (let ((*print-pretty* nil) (*print-circle* t))
                                      (apply #'format nil control arguments))))

(defun equivalent (a b)
  "Like EQUAL, but arrays (not only strings and bit vectors) are compared
element by element, with the same dimensions, so a copy of a vector is
equivalent to the original.  Strings are compared case-sensitively, as by
EQUAL; other objects as by EQL.  The default test of the touchstones that
compare values."
  (cond ((and (consp a) (consp b))
         (and (equivalent (car a) (car b)) (equivalent (cdr a) (cdr b))))
        ((and (arrayp a) (arrayp b) (not (stringp a)) (not (stringp b)))
         (and (equal (array-dimensions a) (array-dimensions b))
              (loop for i below (array-total-size a)
                    always (equivalent (row-major-aref a i) (row-major-aref b i)))))
        (t (equal a b))))

(defclass assay-result ()
  ((touchstone :initarg :touchstone :initform nil :reader result-touchstone
               :documentation "The touchstone assayed against, or NIL for a bare property.")
   (subject :initarg :subject :initform nil :reader result-subject
            :documentation "What was assayed (a function name, a place form, a class name), if given.")
   (trials :initarg :trials :reader result-trials
           :documentation "Trials run, not counting discarded inputs.")
   (discards :initarg :discards :initform 0 :reader result-discards
             :documentation "Inputs discarded because they couldn't be generated.")
   (seed :initarg :seed :reader result-seed
         :documentation "The seed; passing it again repeats the assay exactly.")
   (max-size :initarg :max-size :reader result-max-size)
   (implementation :initarg :implementation :reader result-implementation
                   :documentation "LISP-IMPLEMENTATION-TYPE and -VERSION of the image that ran it.")
   (elapsed :initarg :elapsed :reader result-elapsed
            :documentation "Wall-clock seconds taken, as a rational.")
   (warnings :initarg :warnings :initform '() :reader result-warnings
             :documentation "Findings that don't fail the assay, as strings."))
  (:documentation "The outcome of an assay."))

(defclass hallmark (assay-result) ()
  (:documentation "The record of an assay that passed: what was assayed,
against which touchstone, how many trials, with which seed, on which
implementation."))

(defclass counterexample (assay-result)
  ((input :initarg :input :reader counterexample-input
          :documentation "The failing input after shrinking.")
   (original-input :initarg :original-input :reader counterexample-original-input
                   :documentation "The failing input as first found.")
   (shrinks :initarg :shrinks :reader counterexample-shrinks
            :documentation "Successful shrinking steps from the original to the reported input.")
   (condition :initarg :condition :initform nil :reader counterexample-condition
              :documentation "The error signalled by the property on the shrunk input, if any.")
   (reason :initarg :reason :initform nil :reader counterexample-reason
           :documentation "A description of the failure: the property's second value, or the error's report.")
   (choices :initarg :choices :reader counterexample-choices
            :documentation "The choice sequence that generates the shrunk input.")
   (size :initarg :size :reader counterexample-size
         :documentation "The size of the failing trial; with the choices, it regenerates the input."))
  (:documentation "The record of an assay that failed, with a shrunk failing input."))

(defun counterexample-clause (counterexample)
  "The touchstone clause the counterexample violates, or NIL if it failed
some other way."
  (let ((c (counterexample-condition counterexample)))
    (and (typep c 'clause-violation) (violation-clause c))))

(defgeneric result-passed-p (result)
  (:documentation "True for a HALLMARK, false for a COUNTEREXAMPLE.")
  (:method ((result hallmark)) t)
  (:method ((result counterexample)) nil))

(defun %result-label (result)
  (format nil "~@[~(~a~) ~]~@[~s~]" (result-touchstone result) (result-subject result)))

(defmethod print-object ((result hallmark) stream)
  (print-unreadable-object (result stream :type t)
    (format stream "~@[~a, ~]~d trial~:p, seed ~d"
            (let ((label (%result-label result))) (and (plusp (length label)) label))
            (result-trials result) (result-seed result))))

(defmethod print-object ((result counterexample) stream)
  (let ((*print-circle* t))
   (print-unreadable-object (result stream :type t)
    (format stream "~@[~a, ~]input ~s after ~d trial~:p, seed ~d"
            (let ((label (%result-label result))) (and (plusp (length label)) label))
            (counterexample-input result) (result-trials result) (result-seed result)))))

(defgeneric print-result (result &optional stream)
  (:documentation "Print a report on RESULT to STREAM (default *STANDARD-OUTPUT*).
Returns RESULT."))

(defun %print-common (result stream)
  (format stream "~&  ~d trial~:p~:[~*~;, ~d discarded~], sizes up to ~d, seed ~d~%  ~a, ~,2f s~%"
          (result-trials result) (plusp (result-discards result)) (result-discards result)
          (result-max-size result) (result-seed result)
          (result-implementation result) (float (result-elapsed result) 1d0))
  (dolist (w (result-warnings result))
    (format stream "~&  Warning: ~a~%" w)))

(defmethod print-result ((result hallmark) &optional (stream *standard-output*))
  (let ((label (%result-label result)))
    (format stream "~&Hallmark~:[: ~a~;~*~]~%" (zerop (length label)) label))
  (%print-common result stream)
  result)

(defmethod print-result :around ((result assay-result) &optional (stream *standard-output*))
  (declare (ignore stream))
  ;; Inputs may be circular.
  (let ((*print-circle* t))
    (call-next-method)))

(defmethod print-result ((result counterexample) &optional (stream *standard-output*))
  (let ((label (%result-label result)))
    (format stream "~&Counterexample~:[: ~a~;~*~]~%" (zerop (length label)) label))
  (format stream "~&  Input: ~s~%" (counterexample-input result))
  (when (plusp (counterexample-shrinks result))
    (format stream "~&  (shrunk in ~d step~:p from ~s)~%"
            (counterexample-shrinks result) (counterexample-original-input result)))
  (when (counterexample-clause result)
    (format stream "~&  Clause: ~(~a~)~%" (counterexample-clause result)))
  (when (counterexample-reason result)
    (format stream "~&  Failure: ~a~%" (counterexample-reason result)))
  (%print-common result stream)
  result)

(define-condition assay-failed (error)
  ((result :initarg :result :reader assay-failed-result))
  (:report (lambda (c s)
             (print-result (assay-failed-result c) s)))
  (:documentation "Signalled by ASSERT-HALLMARK when an assay failed."))

(defun assert-hallmark (result)
  "Return RESULT if it is a HALLMARK; otherwise signal ASSAY-FAILED.  For
use inside any test framework."
  (if (result-passed-p result)
      result
      (error 'assay-failed :result result)))
