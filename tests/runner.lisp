;;;; tests/runner.lisp — step 2: running properties, shrinking, results.

(in-package #:cl-assay/tests)

(define-test runner
  :parent cl-assay/tests)

(define-test passing-property
  :parent runner
  (let ((r (assay:check-property (gen:integer) #'integerp :seed 5 :subject 'integerp)))
    (true (typep r 'assay:hallmark))
    (true (assay:result-passed-p r))
    (is = 100 (assay:result-trials r))
    (is = 5 (assay:result-seed r))
    (is eq 'integerp (assay:result-subject r))
    (true (search (lisp-implementation-type) (assay:result-implementation r)))
    (is eq r (assay:assert-hallmark r)))
  (let ((r (assay:check-property (gen:integer) #'integerp)))
    (true (integerp (assay:result-seed r)) "a seed is chosen and recorded")))

(define-test sizes-grow
  :parent runner
  (let ((sizes '()))
    (assay:check-property (gen:sized (lambda (z) (gen:constant z)))
                          (lambda (z) (push z sizes) t)
                          :trials 10 :max-size 20 :seed 1)
    (setf sizes (nreverse sizes))
    (is = 1 (first sizes))
    (is = 20 (car (last sizes)))
    (true (apply #'<= sizes))))

(define-test shrinking-integers
  :parent runner
  (let ((r (assay:check-property (gen:integer) (lambda (n) (< n 1000)) :seed 3)))
    (true (typep r 'assay:counterexample))
    (is = 1000 (assay:counterexample-input r) "shrinks to the boundary")
    (true (>= (assay:counterexample-original-input r) 1000))
    (true (plusp (assay:counterexample-shrinks r))))
  (let ((r (assay:check-property (gen:integer -50 50) (lambda (n) (> n -10)) :seed 3)))
    (is = -10 (assay:counterexample-input r))))

(define-test shrinking-lists
  :parent runner
  (let ((r (assay:check-property (gen:list-of (gen:integer))
                                 (lambda (l) (< (reduce #'+ l) 100))
                                 :seed 11)))
    (false (assay:result-passed-p r))
    (let ((input (assay:counterexample-input r)))
      (true (>= (reduce #'+ input) 100))
      (is equal '(100) input "the simplest failing list")))
  ;; Shrinks through MAP and BIND without any per-type shrinker.
  (let ((r (assay:check-property (gen:bind (gen:integer 0 20)
                                           (lambda (n) (gen:list-of (gen:integer 0 9) :length n)))
                                 (lambda (l) (notany (lambda (x) (= x 7)) l))
                                 :seed 2)))
    (is equal '(7) (assay:counterexample-input r)))
  (let ((r (assay:check-property (gen:string) (lambda (s) (not (find #\z s))) :seed 4)))
    (is equal "z" (assay:counterexample-input r))))

(define-test failures-with-errors-and-reasons
  :parent runner
  (let ((r (assay:check-property (gen:integer 0 100)
                                 (lambda (n) (/ 10 (- n 50)))
                                 :seed 8)))
    (is = 50 (assay:counterexample-input r))
    (true (typep (assay:counterexample-condition r) 'division-by-zero))
    (true (search "DIVISION-BY-ZERO" (assay:counterexample-reason r))))
  (let ((r (assay:check-property (gen:integer 0 100)
                                 (lambda (n) (if (> n 30) (values nil "too big") t))
                                 :seed 8)))
    (is = 31 (assay:counterexample-input r))
    (is equal "too big" (assay:counterexample-reason r))
    (false (assay:counterexample-condition r)))
  ;; Shrinking keeps the kind of failure: an input that fails differently
  ;; (here, by returning false) is not accepted as simpler.
  (let ((r (assay:check-property (gen:integer 0 100)
                                 (lambda (n) (cond ((< n 10) nil)
                                                   ((> n 60) (error "big"))
                                                   (t t)))
                                 :seed 21)))
    (true (or (and (< (assay:counterexample-input r) 10)
                   (null (assay:counterexample-condition r)))
              (and (> (assay:counterexample-input r) 60)
                   (typep (assay:counterexample-condition r) 'simple-error))))))

(define-test reproducible
  :parent runner
  (flet ((run (seed)
           (assay:check-property (gen:list-of (gen:integer)) (lambda (l) (< (length l) 5)) :seed seed)))
    (let ((a (run 77)) (b (run 77)))
      (is equal (assay:counterexample-input a) (assay:counterexample-input b))
      (is equal (assay:counterexample-original-input a) (assay:counterexample-original-input b))
      (is equalp (assay:counterexample-choices a) (assay:counterexample-choices b))
      ;; The recorded choices regenerate the shrunk input.
      (is equal (assay:counterexample-input a)
          (assay::generate (gen:list-of (gen:integer))
                           (assay::make-replay-source (assay:counterexample-choices a))
                           (assay:counterexample-size a))))))

(define-test discards
  :parent runner
  (let ((r (assay:check-property (gen:such-that (lambda (n) (zerop (mod n 3))) (gen:integer 0 10) :tries 1)
                                 (lambda (n) (zerop (mod n 3)))
                                 :seed 1 :trials 20)))
    (true (assay:result-passed-p r))
    (is = 20 (assay:result-trials r))
    (true (plusp (assay:result-discards r))))
  (fail (assay:check-property (gen:such-that #'oddp (gen:constant 2) :tries 1) #'identity
                              :trials 5 :max-discards 10)
      'assay:generator-exhausted))

(define-test reports
  :parent runner
  (let* ((r (assay:check-property (gen:integer) (lambda (n) (< n 10)) :seed 1
                                  :touchstone :example :subject 'less-than-ten))
         (text (with-output-to-string (s) (assay:print-result r s))))
    (true (search "Counterexample: example LESS-THAN-TEN" text))
    (true (search "Input: 10" text))
    (true (search "seed 1" text))
    (true (search "COUNTEREXAMPLE" (princ-to-string r)))
    (fail (assay:assert-hallmark r) 'assay:assay-failed)
    (let ((c (handler-case (assay:assert-hallmark r) (assay:assay-failed (c) c))))
      (is eq r (assay:assay-failed-result c))
      (true (search "Input: 10" (princ-to-string c)))))
  (let* ((r (assay:check-property (gen:integer) #'integerp :seed 1 :trials 3))
         (text (with-output-to-string (s) (assay:print-result r s))))
    (true (search "Hallmark" text))
    (true (search "3 trials" text))))
