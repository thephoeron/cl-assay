;;;; src/runner.lisp — running a property over generated inputs, and
;;;; shrinking failures by their choice sequences.

(in-package #:cl-assay)

(defvar *default-trials* 100 "Trials per assay, unless given.")
(defvar *default-max-size* 100 "The size reached by an assay's last trial, unless given.")
(defvar *default-max-shrinks* 1000
  "The most times a property is re-evaluated while shrinking one failure.")

(defun %implementation ()
  (format nil "~a ~a" (lisp-implementation-type) (lisp-implementation-version)))

(defun %size-for-trial (i trials max-size)
  "Sizes grow evenly from 1 at the first trial to MAX-SIZE at the last."
  (if (<= trials 1)
      max-size
      (+ 1 (floor (* i (- max-size 1)) (- trials 1)))))

(defun %evaluate (predicate value)
  "Call PREDICATE on VALUE.  Return :PASS, :DISCARD, or :FAIL with a reason
and the error signalled, if any."
  (handler-case (multiple-value-bind (ok reason) (funcall predicate value)
                  (if ok
                      :pass
                      (values :fail (and reason (princ-to-string reason)) nil)))
    (discard-input () :discard)
    (clause-violation (e)
      (values :fail (violation-message e) e))
    (error (e)
      (values :fail
              (format nil "~a: ~a" (type-of e)
                      (handler-case (princ-to-string e)
                        (error () "(the error's report itself failed)")))
              e))))

(defun %replay (generator choices size)
  "Regenerate a value from CHOICES at SIZE.  Return the value and the choices
actually used, or NIL if it can't be generated."
  (let ((source (make-replay-source choices)))
    (handler-case (let ((value (generate generator source size)))
                    (values t value (source-choices source)))
      ((or generator-exhausted overrun) () nil))))

(defun %shortlex< (a b)
  "Is choice vector A simpler than B: shorter, or as long and smaller at the
first difference?"
  (or (< (length a) (length b))
      (and (= (length a) (length b))
           (let ((i (mismatch a b)))
             (and i (< (svref a i) (svref b i)))))))

(defun %same-failure-p (condition-a condition-b)
  "Do two failures match: both without an error, violations of the same
clause, or other errors of the same type?"
  (cond ((null condition-a) (null condition-b))
        ((null condition-b) nil)
        ((and (typep condition-a 'clause-violation) (typep condition-b 'clause-violation))
         (eq (violation-clause condition-a) (violation-clause condition-b)))
        (t (eq (type-of condition-a) (type-of condition-b)))))

(defun %shrink-candidates (choices)
  "Simpler variants of the choice vector CHOICES, most promising first:
delete runs of 8, 4, 2 and 1 choices (from the end backward), then set runs
of 8, 4, 2 and 1 nonzero choices to zero."
  (let ((n (length choices))
        (out '()))
    (flet ((add (v) (when (%shortlex< v choices) (push v out))))
      (dolist (k '(8 4 2 1))
        (loop for i from (- n k) downto 0
              do (add (concatenate 'simple-vector (subseq choices 0 i) (subseq choices (+ i k))))))
      (dolist (k '(8 4 2 1))
        (loop for i from 0 to (- n k)
              unless (every #'zerop (subseq choices i (+ i k)))
                do (let ((v (copy-seq choices)))
                     (fill v 0 :start i :end (+ i k))
                     (add v)))))
    (nreverse out)))

(defun %shrink (generator predicate choices size condition max-shrinks)
  "Shrink a failing CHOICES vector at SIZE.  Return the simplest failing
value found, its choices, the number of successful steps, its reason and
its condition.

Two passes alternate until neither helps or MAX-SHRINKS evaluations are
spent: structural edits (%SHRINK-CANDIDATES), taking the first that still
fails; then, for each choice in turn, a binary search for the smallest
value that still fails, which assumes failure is monotone in that choice
(as it usually is, since generators map smaller choices to simpler values)."
  (let ((best choices)
        (best-value nil) (best-reason nil) (best-condition condition)
        (steps 0)
        (evaluations 0))
    (labels ((try (candidate)
               ;; Accept CANDIDATE if it is simpler and fails the same way.
               (when (< evaluations max-shrinks)
                 (multiple-value-bind (ok value used) (%replay generator candidate size)
                   (when (and ok (%shortlex< used best))
                     (incf evaluations)
                     (multiple-value-bind (outcome reason c) (%evaluate predicate value)
                       (when (and (eq outcome :fail) (%same-failure-p condition c))
                         (setf best used best-value value best-reason reason best-condition c)
                         (incf steps)
                         t))))))
             (with-choice (i value)
               (let ((v (copy-seq best)))
                 (setf (svref v i) value)
                 v))
             (minimize (i)
               ;; Binary search for the smallest failing value at index I.
               (let ((lo 0) (hi (svref best i)) (improved nil))
                 (loop while (and (< lo hi) (< i (length best)) (< evaluations max-shrinks))
                       do (let ((mid (floor (+ lo hi) 2)))
                            (if (try (with-choice i mid))
                                (setf hi mid improved t)
                                (setf lo (1+ mid)))))
                 improved)))
      ;; Establish the value, reason and condition for the starting point.
      (multiple-value-bind (ok value used) (%replay generator choices size)
        (declare (ignore ok))
        (setf best-value value best used)
        (multiple-value-bind (outcome reason c) (%evaluate predicate value)
          (declare (ignore outcome))
          (setf best-reason reason best-condition c)))
      (loop
        (let ((improved nil))
          (loop while (some #'try (%shrink-candidates best))
                do (setf improved t))
          (loop for i from 0
                while (< i (length best))
                do (when (and (plusp (svref best i)) (minimize i))
                     (setf improved t)))
          (unless (and improved (< evaluations max-shrinks))
            (return)))))
    (values best-value best steps best-reason best-condition)))

(defun check-property (generator predicate
                       &key (trials *default-trials*) seed
                         (max-size *default-max-size*)
                         (max-shrinks *default-max-shrinks*)
                         (max-discards (* 10 trials))
                         touchstone subject warnings)
  "Run PREDICATE on TRIALS inputs from GENERATOR.  PREDICATE passes by
returning true; it fails by returning false (optionally with a second value
describing the failure), by signalling an error, or by calling VIOLATE; it
may call DISCARD to skip an input it doesn't apply to.  The first failure is
shrunk and a COUNTEREXAMPLE returned; otherwise a HALLMARK.

SEED (an integer) makes the assay repeatable; one is chosen if not given,
and every result records it.  Sizes grow from 1 to MAX-SIZE over the
trials.  Inputs the generator can't produce are discarded; after more than
MAX-DISCARDS, GENERATOR-EXHAUSTED is signalled.  Shrinking re-evaluates PREDICATE at most MAX-SHRINKS times.
TOUCHSTONE and SUBJECT only label the result, and WARNINGS (a list of
strings) is stored in it."
  (check-type trials (integer 1))
  (check-type max-size (integer 1))
  (let* ((seed (or seed (fresh-seed)))
         (prng (make-prng seed))
         (start (get-internal-real-time))
         (passed 0)
         (discards 0))
    (flet ((common ()
             (list :touchstone touchstone :subject subject :trials passed
                   :warnings warnings
                   :discards discards :seed seed :max-size max-size
                   :implementation (%implementation)
                   :elapsed (/ (- (get-internal-real-time) start)
                               internal-time-units-per-second))))
      (loop while (and (< passed trials) (<= discards max-discards))
            do (let* ((size (%size-for-trial passed trials max-size))
                      (source (make-random-source prng))
                      (value (handler-case (list (generate generator source size))
                               ((or generator-exhausted overrun) () nil))))
                 (if (null value)
                     (incf discards)
                     (multiple-value-bind (outcome reason condition)
                         (%evaluate predicate (first value))
                       (declare (ignore reason))
                       (if (eq outcome :discard)
                           (incf discards)
                           (incf passed))
                       (when (eq outcome :fail)
                         (multiple-value-bind (input choices steps reason condition)
                             (%shrink generator predicate (source-choices source)
                                      size condition max-shrinks)
                           (return-from check-property
                             (apply #'make-instance 'counterexample
                                    :input input :original-input (first value)
                                    :shrinks steps :condition condition :reason reason
                                    :choices choices :size size
                                    (common)))))))))
      (when (< passed trials)
        ;; Too many discards: passing with fewer trials than asked would
        ;; overstate the hallmark.
        (error 'generator-exhausted :generator generator))
      (apply #'make-instance 'hallmark (common)))))
