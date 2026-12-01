;;;; tests/touchstones.lisp — step 4: touchstones, assays, and the
;;;; :MACRO-ARGUMENTS and :COMPILER-MACRO touchstones.

(in-package #:cl-assay/tests)

(define-test touchstones
  :parent cl-assay/tests)

;;; ------------------------------------------------------------------
;;; The touchstone layer

(assay:define-touchstone ts-non-negative (function &key (arguments (gen:integer)))
  "FUNCTION never returns a negative number."
  (:clauses (non-negative "The result is not negative." "this test"))
  (values arguments
          (lambda (x)
            (let ((y (funcall function x)))
              (when (minusp y) (assay:violate 'non-negative "Got ~s for ~s." y x))
              t))))

(define-test touchstone-layer
  :parent touchstones
  (true (subsetp '(:macro-arguments :compiler-macro ts-non-negative) (assay:list-touchstones)))
  (true (assay:touchstone-p (assay:find-touchstone :compiler-macro)))
  (fail (assay:find-touchstone :no-such-touchstone))
  (is eq nil (assay:find-touchstone :no-such-touchstone nil))
  (let ((text (with-output-to-string (s) (assay:describe-touchstone :macro-arguments s))))
    (true (search "left-to-right" text))
    (true (search "CLHS 3.1.2.1.2.3" text)))
  (let ((r (assay:assay 'ts-non-negative #'abs :seed 1)))
    (true (assay:result-passed-p r))
    (is eq 'ts-non-negative (assay:result-touchstone r))
    (is eql 100 (assay:result-trials r)))
  (let ((r (assay:assay 'ts-non-negative #'1- :seed 1 :max-size 20)))
    (false (assay:result-passed-p r))
    (is eq 'non-negative (assay:counterexample-clause r))
    (is eql 0 (assay:counterexample-input r) "shrinks to the boundary")
    (is = 20 (assay:result-max-size r) "runner options reach CHECK-PROPERTY")
    (true (search "Clause: non-negative" (with-output-to-string (s) (assay:print-result r s))))))

(define-test discarding
  :parent touchstones
  (let ((r (assay:check-property (gen:integer 0 10)
                                 (lambda (n) (if (oddp n) (assay:discard) (evenp n)))
                                 :seed 4 :trials 30)))
    (true (assay:result-passed-p r))
    (is = 30 (assay:result-trials r))
    (true (plusp (assay:result-discards r))))
  (fail (assay:discard)))

;;; ------------------------------------------------------------------
;;; :MACRO-ARGUMENTS

(defmacro ts-good (a b)
  (let ((ga (gensym)) (gb (gensym)))
    `(let* ((,ga ,a) (,gb ,b)) (list ,ga ,gb))))

(defmacro ts-twice (x) `(list ,x ,x))

(defmacro ts-keys (&key a b)
  (let ((ga (gensym)) (gb (gensym)))
    `(let* ((,ga ,a) (,gb ,b)) (list ,ga ,gb))))

(defmacro ts-eager (x) `',(eval x))

(defmacro ts-strict (x)
  `(let ((v ,x)) (check-type v integer) v))

(defmacro ts-timed (&body body)
  ;; Binds an interned variable around the body: capture.
  `(let ((start (get-internal-real-time)))
     (declare (ignorable start))
     ,@body))

(defmacro ts-timed-hygienic (&body body)
  (let ((start (gensym "START")))
    `(let ((,start (get-internal-real-time)))
       (declare (ignorable ,start))
       ,@body)))

(defmacro ts-with-helper (&body body)
  `(flet ((helper () :macro)) (declare (ignorable #'helper)) ,@body))

(define-test macro-arguments
  :parent touchstones
  (let ((r (assay:check-macro 'ts-good :lambda-list '(a b) :evaluated '(a b) :seed 1)))
    (true (assay:result-passed-p r))
    (is eq :macro-arguments (assay:result-touchstone r))
    (is eq 'ts-good (assay:result-subject r))
    (is equal '() (assay:result-warnings r)))
  (let ((r (assay:check-macro 'ts-twice :lambda-list '(x) :evaluated '(x) :seed 1)))
    (is eq 'assay::once (assay:counterexample-clause r))
    ;; One argument; its value shrinks to whichever simple datum needs
    ;; the fewest choices (here NIL, from the symbol generator).
    (is = 2 (length (assay:call-plan-form (assay:counterexample-input r))))
    (is equal '(x) (assay:call-plan-tags (assay:counterexample-input r))))
  (true (assay:result-passed-p
         (assay:check-macro 'ts-twice :lambda-list '(x) :evaluated '(x) :once nil :seed 1)))
  (let ((r (assay:check-macro 'ts-keys :lambda-list '(&key a b) :evaluated '(a b) :seed 1)))
    (is eq 'assay::left-to-right (assay:counterexample-clause r))
    (is equal '(b a) (assay:call-plan-tags (assay:counterexample-input r))))
  (let ((r (assay:check-macro 'ts-eager :lambda-list '(x) :evaluated '(x) :seed 1)))
    (is eq 'assay::not-at-expansion (assay:counterexample-clause r)))
  ;; Errors from generated calls fail, or are discarded on request.
  (let ((r (assay:check-macro 'ts-strict :lambda-list '(x) :evaluated '(x) :seed 1)))
    (is eq 'assay::runs (assay:counterexample-clause r)))
  (let ((r (assay:check-macro 'ts-strict :lambda-list '(x) :evaluated '(x) :errors :discard
                                         :generators (list 'x (gen:one-of (gen:integer) (gen:string)))
                                         :seed 1)))
    (true (assay:result-passed-p r))
    (true (plusp (assay:result-discards r))))
  (true (assay:result-passed-p
         (assay:check-macro 'ts-strict :lambda-list '(x) :evaluated '(x)
                                       :generators (list 'x (gen:integer)) :seed 1)))
  ;; Misuse is reported before any trial.
  (fail (assay:check-macro 'ts-good :lambda-list '(a b) :evaluated '(c)))
  (fail (assay:check-macro 'ts-good :evaluated '(a)))
  (fail (assay:check-macro 'car :lambda-list '(x))))

(define-test variable-capture
  :parent touchstones
  (is equal '(body) (assay:body-parameters '(&body body)))
  (is equal '(body) (assay:body-parameters '((var value) &body body)))
  (is equal '() (assay:body-parameters '(a &rest more)))
  (let ((warnings (assay:capture-warnings 'ts-timed '(&body body))))
    (is = 1 (length warnings))
    (true (search "sees the expansion's binding of START" (first warnings))))
  (is equal '() (assay:capture-warnings 'ts-timed-hygienic '(&body body)))
  (let ((warnings (assay:capture-warnings 'ts-with-helper '(&body body))))
    (is = 1 (length warnings))
    (true (search "function name HELPER" (first warnings))))
  (is equal '() (assay:capture-warnings 'ts-good '(a b)) "no body, nothing to check")
  ;; In an assay, capture findings are warnings on the hallmark.
  (let ((r (assay:check-macro 'ts-timed :lambda-list '(&body body) :evaluated '(body)
                                        :seed 1 :trials 20)))
    (true (assay:result-passed-p r))
    (is = 1 (length (assay:result-warnings r)))
    (true (search "Warning: Variable capture"
                  (with-output-to-string (s) (assay:print-result r s)))))
  (is equal '() (assay:result-warnings
                 (assay:check-macro 'ts-timed :lambda-list '(&body body) :evaluated '(body)
                                              :capture nil :seed 1 :trials 5))))

;;; ------------------------------------------------------------------
;;; :COMPILER-MACRO

(defun ts-square (x) (* x x))
(define-compiler-macro ts-square (&whole form x)
  (cond ((numberp x) (* x x))
        ((symbolp x) `(* ,x ,x))
        ((and (consp x) (eq (first x) 'quote) (numberp (second x)))
         (* (second x) (second x)))
        (t (let ((g (gensym))) `(let ((,g ,x)) (* ,g ,g))))
        (form)))

;; Diverges for quoted constants: the expansion adds 2, the function 1.
(defun ts-inc (x) (+ x 1))
(define-compiler-macro ts-inc (&whole form x)
  (if (and (consp x) (eq (first x) 'quote)) `(+ ,x 2) form))

;; Reads its argument from &WHOLE, wrong for FUNCALL forms.
(defun ts-wrap (x) (list x))
(define-compiler-macro ts-wrap (&whole whole x)
  (declare (ignore x))
  `(list ,(second whole)))

;; Agrees in value but evaluates its argument twice.
(defun ts-double (x) (* 2 x))
(define-compiler-macro ts-double (x) `(+ ,x ,x))

;; Modifies the form it is given.
(defun ts-mutant (x) x)
(define-compiler-macro ts-mutant (&whole form x)
  (setf (car form) 'identity)
  `(identity ,x))

;; Destructive function, with a compiler macro that agrees.
(defun ts-sorted (list) (sort list #'<))
(define-compiler-macro ts-sorted (list) `(sort ,list #'<))

(define-test compiler-macro
  :parent touchstones
  (let ((r (assay:check-compiler-macro 'ts-square :arguments (gen:tuple (gen:integer)) :seed 1)))
    (true (assay:result-passed-p r))
    (is eq :compiler-macro (assay:result-touchstone r)))
  (let ((r (assay:check-compiler-macro 'ts-inc :arguments (gen:tuple (gen:integer)) :seed 1)))
    (is eq 'assay::direct-expansion (assay:counterexample-clause r))
    (is equal '(0) (assay:counterexample-input r))
    (true (search "gave 2" (assay:counterexample-reason r))))
  (let ((r (assay:check-compiler-macro 'ts-wrap :arguments (gen:tuple (gen:integer)) :seed 1)))
    (is eq 'assay::funcall-form (assay:counterexample-clause r)))
  (let ((r (assay:check-compiler-macro 'ts-double :arguments (gen:tuple (gen:integer)) :seed 1)))
    (is eq 'assay::argument-evaluation (assay:counterexample-clause r))
    (true (search "0 was evaluated 2 times" (assay:counterexample-reason r))))
  (true (assay:result-passed-p
         (assay:check-compiler-macro 'ts-double :arguments (gen:tuple (gen:integer))
                                                :check-evaluation nil :seed 1)))
  (let ((r (assay:check-compiler-macro 'ts-mutant :arguments (gen:tuple (gen:integer)) :seed 1)))
    (is eq 'assay::form-unmodified (assay:counterexample-clause r)))
  (true (assay:result-passed-p
         (assay:check-compiler-macro 'ts-sorted :arguments (gen:tuple (gen:list-of (gen:integer)))
                                                :seed 1))
        "copies keep a destructive function's inputs apart")
  ;; Errors on both sides agree: TS-SQUARE of a string.
  (true (assay:result-passed-p
         (assay:check-compiler-macro 'ts-square :arguments (gen:tuple (gen:string :min-length 1))
                                                :seed 1 :trials 10)))
  (fail (assay:check-compiler-macro 'car :arguments (gen:tuple (gen:integer))))
  (fail (assay:check-compiler-macro 'ts-square)))
