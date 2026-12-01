;;;; tests/objects.lisp — step 6: the :READABLE-PRINTING and :LOAD-FORM
;;;; touchstones.

(in-package #:cl-assay/tests)

(define-test objects
  :parent cl-assay/tests)

;;; ------------------------------------------------------------------
;;; Readable printing

(defstruct ob-point x y)
(defun ob-points () (gen:map (lambda (x y) (make-ob-point :x x :y y)) (gen:integer) (gen:string)))

(defstruct (ob-boa (:constructor make-ob-boa (x))) x)

(defclass ob-thing () ((n :initarg :n :reader ob-n)))
(defun ob-thing= (a b) (and (typep a 'ob-thing) (typep b 'ob-thing) (eql (ob-n a) (ob-n b))))

;; Ignores *PRINT-READABLY*.
(defclass ob-careless (ob-thing) ())
(defmethod print-object ((x ob-careless) stream)
  (format stream "<careless ~a>" (ob-n x))
  x)

;; Readable through #., whatever *READ-EVAL* says.
(defclass ob-dotted (ob-thing) ())
(defun make-ob-dotted (n) (make-instance 'ob-dotted :n n))
(defmethod print-object ((x ob-dotted) stream)
  (if *print-readably*
      (format stream "#.(~s ~s)" 'make-ob-dotted (ob-n x))
      (print-unreadable-object (x stream :type t) (format stream "~a" (ob-n x))))
  x)

;; Correct: #. only when *READ-EVAL* allows, PRINT-NOT-READABLE otherwise.
(defclass ob-careful (ob-thing) ())
(defun make-ob-careful (n) (make-instance 'ob-careful :n n))
(defmethod print-object ((x ob-careful) stream)
  (cond ((and *print-readably* *read-eval*)
         (format stream "#.(~s ~s)" 'make-ob-careful (ob-n x)))
        (*print-readably* (error 'print-not-readable :object x))
        (t (print-unreadable-object (x stream :type t) (format stream "~a" (ob-n x)))))
  x)

;; Signals a plain error, not PRINT-NOT-READABLE.
(defclass ob-grumpy (ob-thing) ())
(defmethod print-object ((x ob-grumpy) stream)
  (if *print-readably*
      (error "Can't print ~a readably." (ob-n x))
      (print-unreadable-object (x stream :type t)))
  x)

;; Correct, but returns NIL from PRINT-OBJECT.
(defclass ob-forgetful (ob-careful) ())
(defmethod print-object ((x ob-forgetful) stream)
  (call-next-method)
  nil)

;; Fails when printing for people.
(defclass ob-fragile (ob-careful) ())
(defmethod print-object ((x ob-fragile) stream)
  (if *print-readably* (call-next-method) (error "Oops."))
  x)

(defun ob-instances (class) (gen:map (lambda (n) (make-instance class :n n)) (gen:integer)))

(define-test readable-printing
  :parent objects
  ;; A default structure prints readably, but inherits the implementation's
  ;; PRINT-OBJECT method; SBCL 2.6.11's returns NIL, against the standard.
  (let ((r (assay:check-readable-printing 'ob-point :instances (ob-points) :seed 1)))
    (is eq :readable-printing (assay:result-touchstone r))
    #+sbcl (is eq 'assay::returns-object (assay:counterexample-clause r))
    #-sbcl (true (assay:result-passed-p r)))
  (true (assay:result-passed-p
         (assay:check-readable-printing 'ob-point :instances (ob-points) :check-return nil :seed 1)))
  (let ((r (assay:check-readable-printing 'ob-boa :instances (gen:map #'make-ob-boa (gen:integer)) :seed 1)))
    (false (assay:result-passed-p r))
    #+sbcl (is eq 'assay::reads-back (assay:counterexample-clause r)
               "SBCL prints #S(...) for a structure with only a BOA constructor"))
  (flet ((assay-class (class &rest options)
           (apply #'assay:check-readable-printing class :instances (ob-instances class)
                                                        :test #'ob-thing= :seed 1 options)))
    (is eq 'assay::reads-back (assay:counterexample-clause (assay-class 'ob-careless)))
    (is eq 'assay::no-read-eval (assay:counterexample-clause (assay-class 'ob-dotted)))
    (true (assay:result-passed-p (assay-class 'ob-careful)))
    (is eq 'assay::prints-readably
        (assay:counterexample-clause (assay-class 'ob-careful :allow-not-readable nil))
        "with *READ-EVAL* false it signals PRINT-NOT-READABLE, which this assay forbids")
    (is eq 'assay::not-readable-condition (assay:counterexample-clause (assay-class 'ob-grumpy)))
    (is eq 'assay::returns-object (assay:counterexample-clause (assay-class 'ob-forgetful)))
    (true (assay:result-passed-p (assay-class 'ob-forgetful :check-return nil)))
    (is eq 'assay::prints-normally (assay:counterexample-clause (assay-class 'ob-fragile)))
    ;; The shrunk counterexample is the simplest instance.
    (is eql 0 (ob-n (assay:counterexample-input (assay-class 'ob-careless)))))
  (fail (assay:check-readable-printing 'ob-careful :instances (ob-instances 'ob-careful))
      'error "a standard class needs :TEST")
  (fail (assay:check-readable-printing 'no-such-class :instances (gen:integer)))
  (fail (assay:check-readable-printing 'ob-point)))

;;; ------------------------------------------------------------------
;;; Load forms

(defstruct ob-saved x y)
(defmethod make-load-form ((x ob-saved) &optional env)
  (make-load-form-saving-slots x :environment env))

(defclass ob-box (ob-thing) ())
(defmethod make-load-form ((x ob-box) &optional env)
  (make-load-form-saving-slots x :environment env))

;; Forgets the slot.
(defclass ob-leaky (ob-thing) ())
(defmethod make-load-form ((x ob-leaky) &optional env)
  (declare (ignore env))
  `(make-instance 'ob-leaky))

;; A creation form that calls a function that doesn't exist at load time.
(defclass ob-broken (ob-thing) ())
(defmethod make-load-form ((x ob-broken) &optional env)
  (declare (ignore env))
  `(ob-no-such-function ,(ob-n x)))

;; Self-referencing nodes: correct with the slot-saving method (creation
;; and initialization forms), wrong when the creation form mentions the
;; node itself.
(defstruct ob-node value next)
(defmethod make-load-form ((x ob-node) &optional env)
  (make-load-form-saving-slots x :environment env))
(defstruct ob-bad-node value next)
(defmethod make-load-form ((x ob-bad-node) &optional env)
  (declare (ignore env))
  `(make-ob-bad-node :value ',(ob-bad-node-value x) :next ',(ob-bad-node-next x)))

(defun ob-loop (make value)
  (let ((node (funcall make value)))
    (setf (slot-value node 'next) node)
    node))

(defun ob-loop= (a b)
  (and (eq (slot-value a 'next) a) (eq (slot-value b 'next) b)
       (eql (slot-value a 'value) (slot-value b 'value))))

(define-test load-forms
  :parent objects
  (let ((r (assay:check-load-form 'ob-saved
                                  :instances (gen:map (lambda (x y) (make-ob-saved :x x :y y))
                                                      (gen:integer) (gen:list-of (gen:string)))
                                  :seed 1)))
    (true (assay:result-passed-p r))
    (is = 100 (assay:result-trials r)))
  #+sbcl
  (let ((r (assay:check-load-form 'ob-point :instances (ob-points) :seed 1 :trials 5)))
    (is eq 'assay::externalizable (assay:counterexample-clause r)
        "SBCL can't dump a structure without a MAKE-LOAD-FORM method")
    (true (search "COMPILE-FILE reported failure" (assay:counterexample-reason r))))
  (flet ((assay-class (class)
           (assay:check-load-form class :instances (ob-instances class) :test #'ob-thing= :seed 1 :trials 10)))
    (true (assay:result-passed-p (assay-class 'ob-box)))
    (let ((r (assay-class 'ob-leaky)))
      (is eq 'assay::equivalent (assay:counterexample-clause r)))
    (let ((r (assay-class 'ob-broken)))
      (is eq 'assay::loads (assay:counterexample-clause r))))
  ;; Circular structure.
  (true (assay:result-passed-p
         (assay:check-load-form 'ob-node
                                :instances (gen:map (lambda (v) (ob-loop #'(lambda (v) (make-ob-node :value v)) v))
                                                    (gen:integer))
                                :test #'ob-loop= :seed 1 :trials 5)))
  (let ((r (assay:check-load-form 'ob-bad-node
                                  :instances (gen:map (lambda (v) (ob-loop #'(lambda (v) (make-ob-bad-node :value v)) v))
                                                      (gen:integer))
                                  ;; Each attempt exhausts SBCL's stack,
                                  ;; so keep them few.
                                  :test #'ob-loop= :seed 1 :trials 1 :max-shrinks 2)))
    (false (assay:result-passed-p r))
    #+sbcl (is eq 'assay::externalizable (assay:counterexample-clause r)
               "SBCL exhausts the stack on the circular creation form; the assay catches that")
    #-sbcl (true (member (assay:counterexample-clause r) '(assay::externalizable assay::equivalent)))
    (true (stringp (princ-to-string r)) "a circular counterexample prints"))
  (fail (assay:check-load-form 'ob-box :instances (ob-instances 'ob-box)))
  (fail (assay:check-load-form 'ob-saved)))

;;; A touchstone's own default runner options, and overriding them.

(assay:define-touchstone ob-few-trials (subject &key)
  "Always passes, in few trials by default."
  (:clauses)
  (:defaults :trials 7)
  (declare (ignore subject))
  (values (gen:integer) (constantly t)))

(define-test touchstone-defaults
  :parent objects
  (is = 7 (assay:result-trials (assay:assay 'ob-few-trials nil :seed 1)))
  (is = 3 (assay:result-trials (assay:assay 'ob-few-trials nil :seed 1 :trials 3))))
