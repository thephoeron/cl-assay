;;;; src/generator.lisp — the generator object.

(in-package #:cl-assay)

(defstruct (generator (:constructor make-generator (function &key name))
                      (:copier nil))
  "A generator of inputs.  FUNCTION is called with a choice source and a
size (a positive integer that grows over an assay's trials) and returns one
value, getting all its randomness from DRAW on the source.  NAME is a short
description for reports."
  (function (error "A generator needs a function.") :type function :read-only t)
  (name nil :read-only t))

(defmethod print-object ((generator generator) stream)
  (print-unreadable-object (generator stream :type t)
    (format stream "~@[~a~]" (generator-name generator))))

(define-condition generator-exhausted (error)
  ((generator :initarg :generator :initform nil :reader generator-exhausted-generator))
  (:report (lambda (c s)
             (format s "Generator ~@[~a ~]couldn't produce an acceptable value."
                     (generator-name (generator-exhausted-generator c)))))
  (:documentation "Signalled when a generator gives up, as SUCH-THAT does
after too many rejected values.  The runner discards that input."))

(defun generate (generator source size)
  "Run GENERATOR on SOURCE at SIZE."
  (funcall (generator-function generator) source size))

(defun generate-sample (generator &key (count 10) (size 10) (seed (fresh-seed)))
  "A list of COUNT values from GENERATOR at SIZE, for looking at what it
produces.  Values that can't be generated are left out."
  (let ((prng (make-prng seed)))
    (loop repeat count
          for value = (handler-case (list (generate generator (make-random-source prng) size))
                        ((or generator-exhausted overrun) () nil))
          when value collect (first value))))
