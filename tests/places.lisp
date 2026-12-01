;;;; tests/places.lisp — step 5: the :SETF-PLACE touchstone.

(in-package #:cl-assay/tests)

(define-test places
  :parent cl-assay/tests)

;;; Places over a three-element vector, defined in each of the ways CL
;;; allows, some correctly and some not.

(defun pl-vector () (gen:vector-of (gen:integer) :length 3))
(defun pl-index () (gen:integer 0 2))
(defun pl-generators () (list 'vec (pl-vector) 'i (pl-index)))

;; A SETF function: correct.
(defun pl-cell (vec i) (svref vec i))
(defun (setf pl-cell) (new vec i) (setf (svref vec i) new))

;; DEFSETF, long form, whose storing form returns NIL instead of the value.
(defun pl-nil-cell (vec i) (svref vec i))
(defsetf pl-nil-cell (vec i) (new)
  `(progn (setf (svref ,vec ,i) ,new) nil))

;; A SETF function that stores a different value than it was given.
(defun pl-clamped (vec i) (svref vec i))
(defun (setf pl-clamped) (new vec i)
  (setf (svref vec i) (if (integerp new) (min new 10) new))
  new)

;; A SETF expander that puts the subforms straight into the storing and
;; accessing forms instead of binding them to temporaries.
(defun pl-raw (vec i) (svref vec i))
(define-setf-expander pl-raw (vec i)
  (let ((store (gensym "STORE")))
    (values '() '() (list store)
            `(setf (svref ,vec ,i) ,store)
            `(svref ,vec ,i))))

;; A SETF expander that reuses the same variable names every time.
(defun pl-stale (vec i) (svref vec i))
(define-setf-expander pl-stale (vec i)
  (values '(pl-v pl-i) (list vec i) '(pl-store)
          '(setf (svref pl-v pl-i) pl-store)
          '(svref pl-v pl-i)))

;; A SETF expander that evaluates the index before the vector.
(defun pl-backwards (vec i) (svref vec i))
(define-setf-expander pl-backwards (vec i)
  (let ((v (gensym "V")) (n (gensym "I")) (store (gensym "STORE")))
    (values (list n v) (list i vec) (list store)
            `(setf (svref ,v ,n) ,store)
            `(svref ,v ,n))))

;; A macro place (CLHS 5.1.2.7): correct.
(defmacro pl-second (list) `(second ,list))

(define-test place-display
  :parent places
  (let ((form (list 'pl-cell (assay:instrument-reference 'vec 0) (assay:instrument-form 'i 1))))
    (is equal "(PL-CELL <VEC #(1 2 3)> <I 1>)"
        (prin1-to-string (assay:display-form form (vector #(1 2 3))))))
  (let ((plan (simplest (assay:call-generator 'pl-cell '(vec i) :evaluated '(vec i)
                                                                :generators (pl-generators)
                                                                :reference t))))
    (is equalp '(#(0 0 0) 0) (assay:call-plan-values plan))
    (true (search "<VEC #(0 0 0)>" (princ-to-string plan)))
    (assay:with-arguments ((assay:call-plan-values plan))
      (is eql 0 (eval (assay:call-plan-form plan))))))

(defun assay-place (accessor &rest options)
  (apply #'assay:check-place accessor :lambda-list '(vec i) :evaluated '(vec i)
                                      :generators (pl-generators)
                                      :new-values (gen:integer)
                                      :seed 1 options))

(define-test setf-place
  :parent places
  (let ((r (assay-place 'pl-cell)))
    (true (assay:result-passed-p r))
    (is eq :setf-place (assay:result-touchstone r))
    (is = 100 (assay:result-trials r)))
  (let ((r (assay-place 'pl-nil-cell)))
    (is eq 'assay::setf-value (assay:counterexample-clause r))
    (true (search "returned NIL" (assay:counterexample-reason r))))
  (let ((r (assay-place 'pl-clamped)))
    (is eq 'assay::read-after-write (assay:counterexample-clause r))
    (is eql 11 (second (assay:counterexample-input r)) "shrinks to the first value clamped"))
  (let ((r (assay-place 'pl-raw)))
    (is eq 'assay::value-after-place (assay:counterexample-clause r)
        "SETF evaluates the value before the subforms hidden in the storing form"))
  (let ((r (assay-place 'pl-stale)))
    (is eq 'assay::fresh-variables (assay:counterexample-clause r)))
  (let ((r (assay-place 'pl-backwards)))
    (is eq 'assay::left-to-right (assay:counterexample-clause r))
    (true (search "in the order (I VEC), not as written, (VEC I)" (assay:counterexample-reason r))))
  (true (assay:result-passed-p (assay-place 'pl-backwards :left-to-right nil))
        "right to left is allowed for a user-defined place when declared")
  ;; A macro place, over lists.
  (true (assay:result-passed-p
         (assay:check-place 'pl-second :lambda-list '(list) :evaluated '(list)
                                       :generators (list 'list (gen:list-of (gen:integer) :min-length 2))
                                       :seed 1)))
  ;; Errors: an index out of range.
  (let ((r (assay:check-place 'pl-cell :lambda-list '(vec i) :evaluated '(vec i)
                                       :generators (list 'vec (pl-vector) 'i (gen:integer 0 5))
                                       :seed 1)))
    (is eq 'assay::runs (assay:counterexample-clause r)))
  (true (assay:result-passed-p
         (assay:check-place 'pl-cell :lambda-list '(vec i) :evaluated '(vec i)
                                     :generators (list 'vec (pl-vector) 'i (gen:integer 0 5))
                                     :errors :discard :seed 1)))
  (fail (assay:check-place 'pl-cell :evaluated '(vec)))
  (fail (assay:check-place 'pl-cell :lambda-list '(vec i) :evaluated '(v))))

(define-test place-subforms-once
  :parent places
  ;; PL-RAW also evaluates its subforms twice under SHIFTF, which reads
  ;; through the accessing form and writes through the storing form.  With
  ;; the order check out of the way, that is the failure found.
  (let ((r (assay:assay (assay:find-touchstone :setf-place) 'pl-raw
                        :lambda-list '(vec i) :evaluated '(vec i)
                        :generators (pl-generators) :new-values (gen:integer) :seed 1)))
    (false (assay:result-passed-p r)))
  (multiple-value-bind (values log)
      (assay:with-arguments ((list (vector 1 2 3) 1 9))
        (assay:run-call `(shiftf (pl-raw ,(assay:instrument-reference 'vec 0)
                                         ,(assay:instrument-reference 'i 1))
                                 ,(assay:instrument-reference :new-value 2))))
    (is equal '(2) values)
    (is = 2 (count 'vec log :key #'car) "evaluated by the accessing and the storing form")))

;;; The default test, EQUIVALENT.  Found in this step: with EQUAL as the
;;; default, a copied vector never matched its original, so every place
;;; holding vectors and every compiler macro returning fresh vectors failed.

(defun ts-pair-vector (a b) (vector a b))
(define-compiler-macro ts-pair-vector (a b) `(vector ,a ,b))

(define-test equivalence
  :parent places
  (true (assay:equivalent #(1 (2 #(3))) (vector 1 (list 2 (vector 3)))))
  (true (assay:equivalent "abc" (copy-seq "abc")))
  (false (assay:equivalent "abc" "ABC") "case-sensitive, as EQUAL")
  (false (assay:equivalent #(1 2) #(1 2 3)))
  (false (assay:equivalent 1 1.0))
  (true (assay:equivalent (make-array '(2 2) :initial-element 0)
                          (make-array '(2 2) :initial-element 0)))
  (false (assay:equivalent (make-array '(2 2) :initial-element 0) (make-array 4 :initial-element 0)))
  (true (assay:result-passed-p
         (assay:check-compiler-macro 'ts-pair-vector
                                     :arguments (gen:tuple (gen:integer) (gen:string))
                                     :seed 1))
        "fresh vectors from both sides are equivalent")
  (true (assay:result-passed-p
         (assay:check-place 'pl-cell :lambda-list '(vec i) :evaluated '(vec i)
                                     :generators (pl-generators) :seed 1))
        "the default NEW-VALUES, any data including vectors"))

;;; Found in step 7 (dogfooding): a place over an object COPY doesn't copy,
;;; such as a hash table, failed SHIFTF falsely, because the old value was
;;; read before SETF changed the shared object.

(defun pl-entry (table key) (gethash key table))
(defun (setf pl-entry) (new table key) (setf (gethash key table) new))

(define-test place-over-shared-object
  :parent places
  (true (assay:result-passed-p
         (assay:check-place 'pl-entry :lambda-list '(table key) :evaluated '(table key)
                                      :generators (list 'table (gen:map (lambda (n)
                                                                          (let ((h (make-hash-table)))
                                                                            (setf (gethash 0 h) n)
                                                                            h))
                                                                        (gen:integer))
                                                        'key (gen:integer 0 2))
                                      :new-values (gen:integer) :seed 1))))
