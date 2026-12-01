;;;; tests/instrument.lisp — step 3: instrumented forms, macro-call
;;;; templates, and evaluation-order checks.

(in-package #:cl-assay/tests)

(define-test instrument
  :parent cl-assay/tests)

;;; Macros with known evaluation behaviour.

(defmacro ins-twice (x) `(+ ,x ,x))

(defmacro ins-good (a b)
  (let ((ga (gensym)) (gb (gensym)))
    `(let* ((,ga ,a) (,gb ,b)) (list ,ga ,gb))))

(defmacro ins-backwards (a b)
  (let ((ga (gensym)) (gb (gensym)))
    `(let* ((,gb ,b) (,ga ,a)) (list ,ga ,gb))))

(defmacro ins-drops (a b)
  (declare (ignore b))
  `(list ,a))

(defmacro ins-eager (x)
  ;; Evaluates its argument at macroexpansion time.
  `',(eval x))

(defmacro ins-keys (&key a b)
  ;; Evaluates A before B whatever order the call gives them in.
  (let ((ga (gensym)) (gb (gensym)))
    `(let* ((,ga ,a) (,gb ,b)) (list ,ga ,gb))))

(defmacro ins-with ((var value) &body body)
  `(let ((,var ,value)) ,@body))

(defun ins-check (form expected &rest keys)
  (multiple-value-bind (values log error) (assay:run-call form)
    (declare (ignore values))
    (when error (error error))
    (apply #'assay:check-evaluations log expected keys)))

(define-test instrumented-forms
  :parent instrument
  (let ((form (assay:instrument-form :x '(1 2))))
    (assay:with-evaluation-log (entries)
      (is equal '(1 2) (eval form))
      (is equal '(1 2) (eval form))
      (is equal '((:x . :run) (:x . :run)) (entries))))
  (is equal '(1 2) (eval (assay:instrument-form :x '(1 2))) "no log, no recording")
  (multiple-value-bind (values log error)
      (assay:run-call `(ins-twice ,(assay:instrument-form :x 3)))
    (is equal '(6) values)
    (is equal '((:x . :run) (:x . :run)) log)
    (false error))
  (multiple-value-bind (values log error)
      (assay:run-call `(ins-twice ,(assay:instrument-form :x 3)) :evaluator :eval)
    (is equal '(6) values)
    (is = 2 (length log))
    (false error))
  (multiple-value-bind (values log error)
      (assay:run-call `(ins-twice ,(assay:instrument-form :x "no")))
    (false values)
    (is = 2 (length log) "both arguments were evaluated before + failed")
    (true (typep error 'type-error))))

(define-test evaluation-checks
  :parent instrument
  (flet ((i (tag value) (assay:instrument-form tag value)))
    (is equal '() (ins-check `(ins-good ,(i :a 1) ,(i :b 2)) '(:a :b)))
    (is equal '((:evaluated-n-times :x 2)) (ins-check `(ins-twice ,(i :x 1)) '(:x)))
    (is equal '() (ins-check `(ins-twice ,(i :x 1)) '(:x) :once nil))
    (is equal '((:out-of-order (:a :b) (:b :a)))
        (ins-check `(ins-backwards ,(i :a 1) ,(i :b 2)) '(:a :b)))
    (is equal '() (ins-check `(ins-backwards ,(i :a 1) ,(i :b 2)) '(:a :b) :left-to-right nil))
    (is equal '((:not-evaluated :b)) (ins-check `(ins-drops ,(i :a 1) ,(i :b 2)) '(:a :b)))
    (is equal '() (ins-check `(ins-drops ,(i :a 1) ,(i :b 2)) '(:a :b) :once :at-most))
    (is equal '((:evaluated-at-expansion :x)) (ins-check `(ins-eager ,(i :x 5)) '(:x)))
    (is equal '() (ins-check `(ins-eager ,(i :x 5)) '(:x) :at-expansion :allow))
    ;; Keys evaluated in lambda-list order rather than call order.
    (is equal '() (ins-check `(ins-keys :a ,(i :a 1) :b ,(i :b 2)) '(:a :b)))
    (is equal '((:out-of-order (:b :a) (:a :b)))
        (ins-check `(ins-keys :b ,(i :b 2) :a ,(i :a 1)) '(:b :a))))
  (is string= "X was evaluated 2 times." (assay:describe-violation '(:evaluated-n-times x 2)))
  (true (search "order" (assay:describe-violation '(:out-of-order (a b) (b a))))))

(define-test lambda-list-parsing
  :parent instrument
  (is equal '(a b) (assay:lambda-list-parameters '(a b)))
  (is equal '(a b c) (assay:lambda-list-parameters '(&whole w a &optional b &rest c)))
  (is equal '(a body) (assay:lambda-list-parameters '(&environment e a &body body)))
  (is equal '(a rest) (assay:lambda-list-parameters '(a . rest)))
  (is equal '(var value body) (assay:lambda-list-parameters '((var value) &body body)))
  (is equal '(x y z k) (assay:lambda-list-parameters '(&optional ((x y) nil) z &key ((:key k) 1) &aux q)))
  (is equal '(p q) (assay:lambda-list-parameters '(&key ((:k (p q))) &allow-other-keys)))
  (is equal '((:required a) (:optional b) (:rest c) (:key :d d))
      (assay::%parse-macro-lambda-list '(a &optional (b 1 b-p) &rest c &key d))))

(defun plans (generator &key (count 100) (seed 3) (size 30))
  (assay:generate-sample generator :count count :seed seed :size size))

(define-test call-generation
  :parent instrument
  (let ((g (assay:call-generator 'ins-good '(a b) :evaluated '(a b))))
    (let ((plan (simplest g)))
      (true (assay:call-plan-p plan))
      (is equal '(a b) (assay:call-plan-tags plan))
      (is eq 'ins-good (first (assay:call-plan-form plan)))
      (is equal (list (assay:instrument-form 'a 0) (assay:instrument-form 'b 0))
          (rest (assay:call-plan-form plan)))
      (is equal '((a . 0) (b . 0)) (assay:call-plan-arguments plan))))
  ;; Unevaluated parameters get forms, not instrumented values.
  (let* ((g (assay:call-generator 'ins-with '((var value) &body body)
                                  :evaluated '(value body)
                                  :generators (list 'var (gen:member 'v 'w)
                                                    'value (gen:integer 0 9)))))
    (let ((plan (simplest g)))
      (is equal '(value) (assay:call-plan-tags plan) "no body forms in the simplest call")
      (is eq 'v (first (second (assay:call-plan-form plan)))))
    (dolist (plan (plans g))
      (let ((form (assay:call-plan-form plan)))
        (true (member (first (second form)) '(v w)))
        (is equal (cons 'value (loop for i from 0 below (length (cddr form)) collect (list 'body i)))
            (assay:call-plan-tags plan))
        (is equal '() (ins-check form (assay:call-plan-tags plan))))))
  ;; Optionals form a prefix; keys come in varying orders.
  (let ((g (assay:call-generator 'list '(&optional a b c) :evaluated '(a b c))))
    (dolist (plan (plans g))
      (true (member (assay:call-plan-tags plan) '(() (a) (a b) (a b c)) :test #'equal))))
  (let* ((g (assay:call-generator 'ins-keys '(&key a b) :evaluated '(a b)))
         (orders (remove-duplicates (mapcar #'assay:call-plan-tags (plans g)) :test #'equal)))
    (true (subsetp '(() (a) (b) (a b) (b a)) orders :test #'equal))
    (is equal '() (assay:call-plan-tags (simplest g))))
  ;; &rest with &key: the rest list is the keyword arguments.
  (let ((g (assay:call-generator 'list '(&rest all &key a) :evaluated '(a))))
    (dolist (plan (plans g :count 30))
      (true (member (length (rest (assay:call-plan-form plan))) '(0 2)))))
  ;; Nested patterns.
  (let ((g (assay:call-generator 'ins-with '((var value) &body body) :evaluated '(value))))
    (true (consp (second (assay:call-plan-form (simplest g)))))))

(define-test evaluation-properties
  :parent instrument
  ;; The instrumentation and the runner together: find and shrink a
  ;; double evaluation, an ordering fault and a dropped argument.
  (flet ((assay-macro (operator lambda-list evaluated &key (seed 1) generators)
           (assay:check-property
            (assay:call-generator operator lambda-list :evaluated evaluated
                                                       :generators generators)
            (lambda (plan)
              (multiple-value-bind (values log error) (assay:run-call (assay:call-plan-form plan))
                (declare (ignore values))
                (if error
                    (values nil (princ-to-string error))
                    (let ((violations (assay:check-evaluations log (assay:call-plan-tags plan))))
                      (values (null violations)
                              (format nil "~{~a~^ ~}" (mapcar #'assay:describe-violation violations)))))))
            :seed seed :trials 50 :subject operator)))
    (true (assay:result-passed-p (assay-macro 'ins-good '(a b) '(a b))))
    ;; INS-TWICE adds its argument to itself, so it needs numbers; with
    ;; the default values the first failure is a TYPE-ERROR instead.
    (let ((r (assay-macro 'ins-twice '(x) '(x) :generators (list 'x (gen:integer)))))
      (false (assay:result-passed-p r))
      (is equal (list 'ins-twice (assay:instrument-form 'x 0))
          (assay:call-plan-form (assay:counterexample-input r)))
      (true (search "evaluated 2 times" (assay:counterexample-reason r))))
    (let ((r (assay-macro 'ins-keys '(&key a b) '(a b))))
      (false (assay:result-passed-p r))
      (is equal '(b a) (assay:call-plan-tags (assay:counterexample-input r))
          "shrinks to the one call order that fails"))
    (let ((r (assay-macro 'ins-drops '(a b) '(a b))))
      (true (search "B was never evaluated" (assay:counterexample-reason r))))))
