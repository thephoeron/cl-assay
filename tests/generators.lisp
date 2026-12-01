;;;; tests/generators.lisp — step 2: the PRNG, choice sequences and generators.

(in-package #:cl-assay/tests)

(define-test generators
  :parent cl-assay/tests)

(define-test prng
  :parent generators
  ;; SplitMix64's first output for seed 0 is the published reference value.
  (is = #xE220A8397B1DCDAF (assay::prng-next (assay::make-prng 0)))
  (let ((a (assay::make-prng 42)) (b (assay::make-prng 42)))
    (is equal (loop repeat 5 collect (assay::prng-next a))
        (loop repeat 5 collect (assay::prng-next b))))
  (let ((p (assay::make-prng 1)))
    (true (loop repeat 200 always (< -1 (assay::prng-below p 7) 7)))
    (true (loop repeat 50 always (< -1 (assay::prng-below p (expt 10 40)) (expt 10 40)))
          "bounds above 2^64")))

(define-test draw-integer
  :parent generators
  ;; Every integer in the range is reachable, every draw is in range, and
  ;; lowering the first (distance) choice never moves the result away from
  ;; the origin.
  (dolist (case '((0 0) (-5 5) (0 10) (-10 0) (3 9) (-9 -2) (-3 20) (-20 3)))
    (destructuring-bind (low high) case
      (let* ((origin (max low (min high 0)))
             (values (loop for d from 0 to (max (- high origin) (- origin low))
                           append (loop for side from 0 to 1
                                        collect (assay::draw-integer
                                                 (assay::make-replay-source (vector d side))
                                                 low high)))))
        (is equal (loop for i from low to high collect i)
            (sort (remove-duplicates values) #'<)
            "~a: every member reachable" case)
        (true (loop for (a b) on values while b
                    always (<= (abs (- a origin)) (abs (- b origin))))
              "~a: distance from the origin never decreases" case)))))

(define-test choice-sources
  :parent generators
  (let* ((source (assay::make-random-source (assay::make-prng 7)))
         (drawn (loop repeat 10 collect (assay::draw source 100)))
         (replay (assay::make-replay-source (assay::source-choices source))))
    (is equal drawn (loop repeat 10 collect (assay::draw replay 100)) "replay repeats the draws")
    (is = 0 (assay::draw replay 100) "past the end of the prefix, choices are 0"))
  (let ((replay (assay::make-replay-source #(50))))
    (is = 9 (assay::draw replay 10) "a recorded choice too large is clamped"))
  (let ((assay:*max-choices* 5)
        (source (assay::make-random-source (assay::make-prng 1))))
    (fail (loop repeat 6 do (assay::draw source 2)) 'assay::overrun)))

(defun simplest (generator &optional (size 50))
  "The value GENERATOR gives when every choice is 0."
  (assay::generate generator (assay::make-replay-source #()) size))

(define-test simplest-values
  :parent generators
  (is eql 0 (simplest (gen:integer)))
  (is eql 5 (simplest (gen:integer 5 10)))
  (is eql -3 (simplest (gen:integer -10 -3)))
  (is eql 0 (simplest (gen:integer -10 10)))
  (is eql 7 (simplest (gen:integer 7 nil)))
  (is eql -2 (simplest (gen:integer nil -2)))
  (is eql 0 (simplest (gen:rational)))
  (is eql 0d0 (simplest (gen:double-float)))
  (is eql 0f0 (simplest (gen:single-float)))
  (is eql 1.5d0 (simplest (gen:double-float 1.5d0 2d0)))
  (is eql nil (simplest (gen:boolean)))
  (is eql :x (simplest (gen:member :x :y :z)))
  (is eql 0 (simplest (gen:one-of (gen:integer) (gen:string))))
  (is eql #\a (simplest (gen:character)))
  (is equal "" (simplest (gen:string)))
  (is equal '() (simplest (gen:list-of (gen:integer))))
  (is equal '(0 0) (simplest (gen:list-of (gen:integer) :min-length 2)))
  (is equalp #() (simplest (gen:vector-of (gen:integer))))
  (is eq nil (simplest (gen:symbol)))
  (is eq :a (simplest (gen:keyword)))
  (is equal '(0 nil) (simplest (gen:tuple (gen:integer) (gen:boolean))))
  (is equal '(0 . "") (simplest (gen:cons-of (gen:integer) (gen:string))))
  (is eql 0 (simplest (gen:any))))

(defun sample (generator &key (count 200) (size 50) (seed 1))
  (assay:generate-sample generator :count count :size size :seed seed))

(define-test generator-ranges
  :parent generators
  (true (every (lambda (x) (<= 5 x 10)) (sample (gen:integer 5 10))))
  (true (every (lambda (x) (<= -3 x)) (sample (gen:integer -3 nil))))
  (true (every (lambda (x) (<= x 4)) (sample (gen:integer nil 4))))
  (true (every #'integerp (sample (gen:integer))))
  (true (< 1 (length (remove-duplicates (sample (gen:integer))))) "not constant")
  (true (every #'rationalp (sample (gen:rational))))
  (true (every (lambda (x) (and (typep x 'double-float) (<= 1d0 x 2d0)))
               (sample (gen:double-float 1d0 2d0))))
  (true (every (lambda (x) (typep x 'single-float)) (sample (gen:single-float))))
  (true (every (lambda (x) (<= x 0d0)) (sample (gen:double-float nil 0d0))))
  (true (every #'standard-char-p (sample (gen:character :standard t))))
  (true (every #'characterp (sample (gen:character))))
  (true (every (lambda (l) (<= 2 (length l) 4)) (sample (gen:list-of (gen:boolean) :min-length 2 :max-length 4))))
  (true (every (lambda (s) (and (stringp s) (= 3 (length s)))) (sample (gen:string :length 3))))
  (true (every #'simple-vector-p (sample (gen:vector-of (gen:integer)))))
  (true (some (lambda (l) (> (length l) 3)) (sample (gen:list-of (gen:integer)))) "lists grow with the size")
  (true (every (lambda (x) (member x '(:x :y))) (sample (gen:member :x :y))))
  (true (every #'keywordp (sample (gen:keyword))))
  (true (every #'symbolp (sample (gen:symbol))))
  (true (every (lambda (x) (typep x '(or integer string))) (sample (gen:one-of (gen:integer) (gen:string))))))

(define-test generator-combinators
  :parent generators
  (true (every #'evenp (sample (gen:map (lambda (x) (* 2 x)) (gen:integer)))))
  (true (every (lambda (l) (= (first l) (length (second l))))
               (sample (gen:bind (gen:integer 0 5)
                                 (lambda (n) (gen:tuple (gen:constant n)
                                                        (gen:list-of (gen:boolean) :length n)))))))
  (true (every #'oddp (sample (gen:such-that #'oddp (gen:integer)))))
  (fail (simplest (gen:such-that #'oddp (gen:constant 2) :tries 5)) 'assay:generator-exhausted)
  (is equal '(1 2 3) (simplest (gen:sized (lambda (size) (gen:constant (list 1 2 size)))) 3))
  (true (every (lambda (x) (typep x '(or number character string symbol list vector)))
               (sample (gen:any)))))

(define-test generator-determinism
  :parent generators
  (let ((g (gen:list-of (gen:any))))
    (is equalp (sample g :seed 99 :count 20) (sample g :seed 99 :count 20))
    (isnt equalp (sample g :seed 99 :count 20) (sample g :seed 100 :count 20)))
  ;; A generator that never stops drawing overruns and is left out.
  (let ((endless (assay:make-generator (lambda (s z) (declare (ignore z))
                                         (loop (assay::draw s 2)))
                                       :name "endless")))
    (is equal '() (assay:generate-sample endless :count 3))))
