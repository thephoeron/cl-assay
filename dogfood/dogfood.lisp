;;;; dogfood.lisp — step 7: cl-assay on real code.  Run with the
;;;; libraries loaded; prints one report per assay.

(defpackage #:cl-assay-dogfood
  (:use #:cl)
  (:local-nicknames (#:gen #:cl-assay/gen) (#:a #:alexandria)))

(in-package #:cl-assay-dogfood)

(defvar *results* '())

(defmacro run (label form)
  `(let ((result (handler-case ,form
                   (error (e) (format nil "SETUP ERROR ~a: ~a" (type-of e) e)))))
     (push (cons ,label result) *results*)
     (format t "~&~%=== ~a~%" ,label)
     (if (typep result 'cl-assay:assay-result)
         (cl-assay:print-result result)
         (format t "~a~%" result))
     (finish-output)))

;;; Generators shared below.
(defun small-int () (gen:integer -100 100))
(defun hash-tables ()
  (gen:map (lambda (pairs)
             (let ((h (make-hash-table :test 'equal)))
               (loop for (k . v) in pairs do (setf (gethash k h) v))
               h))
           (gen:list-of (gen:cons-of (gen:integer 0 5) (small-int)))))
(defun sequences ()
  (gen:one-of (gen:list-of (small-int)) (gen:vector-of (small-int)) (gen:string)))
(defun non-empty-sequences ()
  (gen:one-of (gen:list-of (small-int) :min-length 1)
              (gen:vector-of (small-int) :min-length 1)))
(defun applying-test (&rest arguments)
  "Compare two functions by calling them on ARGUMENTS."
  (lambda (f g)
    (and (functionp f) (functionp g)
         (equal (multiple-value-list (ignore-errors (apply f arguments)))
                (multiple-value-list (ignore-errors (apply g arguments)))))))
(defun hash-table= (a b)
  (and (hash-table-p a) (hash-table-p b)
       (= (hash-table-count a) (hash-table-count b))
       (loop for k being the hash-keys of a using (hash-value v)
             always (multiple-value-bind (w found) (gethash k b)
                      (and found (cl-assay:equivalent v w))))))

;;; ------------------------------------------------------------------
;;; alexandria

(run "alexandria:when-let, macro arguments"
     (cl-assay:check-macro 'a:when-let :lambda-list '(((var form)) &body body)
                                       :evaluated '(form body)
                                       :generators (list 'var (gen:member 'x 'y)
                                                         'form (gen:integer 1 9))
                                       :seed 1))
(run "alexandria:if-let, macro arguments"
     (cl-assay:check-macro 'a:if-let :lambda-list '(((var form)) then &optional else)
                                     :evaluated '(form then else)
                                     :generators (list 'var (gen:member 'x 'y))
                                     :once :at-most :seed 1))
(run "alexandria:xor, macro arguments (documented to stop early)"
     (cl-assay:check-macro 'a:xor :lambda-list '(&rest datums) :evaluated '(datums)
                                  :once :at-most :seed 1))
(run "alexandria:multiple-value-prog2, macro arguments"
     (cl-assay:check-macro 'a:multiple-value-prog2 :lambda-list '(first-form second-form &body forms)
                                                   :evaluated '(first-form second-form forms)
                                                   :seed 1))
(run "alexandria:ensure-gethash, macro arguments (default evaluated only if missing)"
     (cl-assay:check-macro 'a:ensure-gethash :lambda-list '(key hash-table &optional default)
                                             :evaluated '(key hash-table default)
                                             :generators (list 'key (gen:integer 0 5)
                                                               'hash-table (hash-tables))
                                             :once (list 'key 'hash-table) :seed 1))
(run "alexandria:emptyp, compiler macro"
     (cl-assay:check-compiler-macro 'a:emptyp :arguments (gen:tuple (sequences)) :seed 1))
(run "alexandria:length=, compiler macro"
     (cl-assay:check-compiler-macro 'a:length= :arguments (gen:list-of (gen:one-of (gen:integer 0 5) (sequences))
                                                                       :min-length 1)
                                               :seed 1))
(run "alexandria:curry, compiler macro"
     (cl-assay:check-compiler-macro 'a:curry :arguments (gen:tuple (gen:member #'+ #'list #'max) (small-int))
                                             :test (applying-test 1 2) :seed 1))
(run "alexandria:rcurry, compiler macro"
     (cl-assay:check-compiler-macro 'a:rcurry :arguments (gen:tuple (gen:member #'- #'list #'max) (small-int))
                                              :test (applying-test 1 2) :seed 1))
(run "alexandria:compose, compiler macro"
     (cl-assay:check-compiler-macro 'a:compose :arguments (gen:list-of (gen:member #'1+ #'- #'abs) :min-length 1)
                                               :test (applying-test 5) :seed 1))
(run "alexandria:first-elt, setf place"
     (cl-assay:check-place 'a:first-elt :lambda-list '(sequence) :evaluated '(sequence)
                                        :generators (list 'sequence (non-empty-sequences))
                                        :new-values (small-int) :seed 1))
(run "alexandria:last-elt, setf place"
     (cl-assay:check-place 'a:last-elt :lambda-list '(sequence) :evaluated '(sequence)
                                       :generators (list 'sequence (non-empty-sequences))
                                       :new-values (small-int) :seed 1))

;;; ------------------------------------------------------------------
;;; serapeum

(run "serapeum:nor, macro arguments (stops early)"
     (cl-assay:check-macro 'serapeum:nor :lambda-list '(&rest forms) :evaluated '(forms)
                                         :once :at-most :seed 1))
(run "serapeum:nand, macro arguments (stops early)"
     (cl-assay:check-macro 'serapeum:nand :lambda-list '(&rest forms) :evaluated '(forms)
                                          :once :at-most :seed 1))
(run "serapeum:lret, macro arguments"
     (cl-assay:check-macro 'serapeum:lret :lambda-list '(((var value)) &body body)
                                          :evaluated '(value body)
                                          :generators (list 'var (gen:member 'x 'y))
                                          :seed 1))
(run "serapeum:vect, compiler macro"
     (cl-assay:check-compiler-macro 'serapeum:vect :arguments (gen:list-of (small-int)) :seed 1))
(run "serapeum:in, compiler macro"
     (cl-assay:check-compiler-macro 'serapeum:in :arguments (gen:list-of (gen:integer 0 5) :min-length 1)
                                                 :seed 1))
(run "serapeum:true, compiler macro"
     (cl-assay:check-compiler-macro 'serapeum:true :arguments (gen:tuple (gen:any)) :seed 1))
(run "serapeum:pad-start, compiler macro"
     (cl-assay:check-compiler-macro 'serapeum:pad-start
                                    :arguments (gen:tuple (gen:string :max-length 5) (gen:integer 0 8)
                                                          (gen:character :standard t))
                                    :seed 1))
(run "serapeum:pad-end, compiler macro"
     (cl-assay:check-compiler-macro 'serapeum:pad-end
                                    :arguments (gen:tuple (gen:string :max-length 5) (gen:integer 0 8)
                                                          (gen:character :standard t))
                                    :seed 1))
(run "serapeum:href, compiler macro"
     (cl-assay:check-compiler-macro 'serapeum:href :arguments (gen:tuple (hash-tables) (gen:integer 0 5))
                                                   :seed 1))
(run "serapeum:href, setf place"
     (cl-assay:check-place 'serapeum:href :lambda-list '(table key) :evaluated '(table key)
                                          :generators (list 'table (hash-tables) 'key (gen:integer 0 5))
                                          :new-values (small-int) :seed 1))
(run "serapeum:queue, readable printing"
     (cl-assay:check-readable-printing 'serapeum:queue
                                       :instances (gen:map (lambda (xs) (apply #'serapeum:queue xs))
                                                           (gen:list-of (small-int)))
                                       :test (lambda (a b) (equal (serapeum:qlist a) (serapeum:qlist b)))
                                       :seed 1))

;;; ------------------------------------------------------------------
;;; fset

(defun fset-sets () (gen:map (lambda (xs) (fset:convert 'fset:set xs)) (gen:list-of (small-int))))
(defun fset-maps () (gen:map (lambda (ps) (fset:convert 'fset:map ps))
                             (gen:list-of (gen:cons-of (gen:integer 0 9) (small-int)))))
(defun fset= (a b) (fset:equal? a b))

(run "fset set, readable printing"
     (cl-assay:check-readable-printing 'fset:set :instances (fset-sets) :test #'fset= :seed 1))
(run "fset map, readable printing"
     (cl-assay:check-readable-printing 'fset:map :instances (fset-maps) :test #'fset= :seed 1))
(run "fset set, load form"
     (cl-assay:check-load-form 'fset:set :instances (fset-sets) :test #'fset= :seed 1 :trials 25))
(run "fset map, load form"
     (cl-assay:check-load-form 'fset:map :instances (fset-maps) :test #'fset= :seed 1 :trials 25))

;;; ------------------------------------------------------------------
;;; The Project's libraries

(run "cl-failpoints:failpoint, macro arguments (body once; args only when enabled)"
     (cl-assay:check-macro 'cl-failpoints:failpoint :lambda-list '((name &rest args) &body body)
                                                    :evaluated '(args body)
                                                    :generators (list 'name (gen:member 'dogfood-site))
                                                    :once :at-most :seed 1))
(run "cl-failpoints:failpoint, body evaluated exactly once when nothing is enabled"
     (cl-assay:check-macro 'cl-failpoints:failpoint :lambda-list '((name) &body body)
                                                    :evaluated '(body)
                                                    :generators (list 'name (gen:member 'dogfood-site))
                                                    :seed 1))
(run "cl-failpoints:coverage-report, readable printing"
     (cl-assay:check-readable-printing 'cl-failpoints::coverage-report
                                       :instances (gen:map (lambda (n) (declare (ignore n))
                                                             (cl-failpoints:failpoint-coverage))
                                                           (gen:integer 0 0))
                                       :test (constantly t) :seed 1 :trials 5))
(run "cl-interleave:cell-ref, setf place"
     (cl-assay:check-place 'cl-interleave:cell-ref :lambda-list '(cell) :evaluated '(cell)
                                                   :generators (list 'cell (gen:map #'cl-interleave:make-cell (small-int)))
                                                   :new-values (small-int) :seed 1))
(run "cl-interleave:cell, readable printing"
     (cl-assay:check-readable-printing 'cl-interleave:cell
                                       :instances (gen:map #'cl-interleave:make-cell (small-int))
                                       :seed 1))
(run "cl-interleave:with-lock-held, macro arguments"
     (cl-assay:check-macro 'cl-interleave:with-lock-held :lambda-list '((place) &body body)
                                                         :evaluated '(place body)
                                                         :generators (list 'place (gen:map (lambda (n) (declare (ignore n)) (cl-interleave:make-lock))
                                                                                          (gen:integer 0 0)))
                                                         :seed 1))
(run "cl-interleave:with-recursive-lock-held, macro arguments (TIMEOUT documented as ignored)"
     (cl-assay:check-macro 'cl-interleave:with-recursive-lock-held :lambda-list '((place &key timeout) &body body)
                                                                   :evaluated '(place body)
                                                                   :generators (list 'place (gen:map (lambda (n) (declare (ignore n)) (cl-interleave:make-recursive-lock))
                                                                                                    (gen:integer 0 0))
                                                                                     'timeout (gen:member 1 5))
                                                                   :seed 1))

;;; Summary
(format t "~&~%=== SUMMARY~%")
(dolist (entry (reverse *results*))
  (let ((r (cdr entry)))
    (format t "~&~a~50t ~a~%"
            (car entry)
            (cond ((not (typep r 'cl-assay:assay-result)) "setup error")
                  ((cl-assay:result-passed-p r) (format nil "hallmark (~d trials)" (cl-assay:result-trials r)))
                  (t (format nil "counterexample: ~(~a~)" (or (cl-assay:counterexample-clause r) "error")))))))
