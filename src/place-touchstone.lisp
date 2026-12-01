;;;; src/place-touchstone.lisp — the :SETF-PLACE touchstone.
;;;;
;;;; CLHS 5.1.1.1 and 5.1.1.2 give the rules: a setf expansion has
;;;; temporaries matched to value forms, fresh variable names every time,
;;;; and a storing form that returns the store variables' values; SETF,
;;;; SHIFTF and the other place macros evaluate each subform exactly once,
;;;; the place's subforms in the order of the expansion's value forms, and
;;;; the other subforms of the macro call left to right after them.  For
;;;; user-defined places, left to right *as written* is a convention, which
;;;; CLHS requires only of the standardized places.

(in-package #:cl-assay)

(defun %tags-in (form)
  "Tags of the instrumented forms inside FORM, in order of appearance."
  (let ((out '()))
    (labels ((walk (x)
               (multiple-value-bind (tag found) (%instrumented-tag x)
                 (cond (found (push tag out))
                       ((consp x)
                        (loop for tail on x
                              do (walk (car tail))
                              while (consp (cdr tail))))))))
      (walk form))
    (nreverse out)))

(defun %first-evaluations (log tags)
  "The TAGS that LOG shows evaluated, in order of first evaluation."
  (remove-if-not (lambda (tag) (member tag tags :test #'equal))
                 (remove-duplicates (mapcar #'car log) :test #'equal :from-end t)))

(define-touchstone :setf-place
    (accessor &key lambda-list evaluated generators (new-values (cl-assay/gen:any :depth 1))
              (test #'equivalent) (copy #'%copy-datum) (left-to-right t) (errors :fail))
  "ACCESSOR's place forms obey the setf protocol.  LAMBDA-LIST describes a
place form (ACCESSOR . arguments) as a macro lambda list; EVALUATED names
the parameters whose forms are evaluated; GENERATORS gives their values by
parameter, NEW-VALUES the values stored.  Each trial stores a new value
with SETF and reads it back, then reads the place, stores with SHIFTF and
reads back, each stage on its own copy of the arguments made by COPY
(objects COPY doesn't copy, such as hash tables and structures by default,
are shared between the stages); values are compared with TEST (default
EQUIVALENT).
Only places with one store variable are assayed; others are discarded.
ERRORS is :FAIL or :DISCARD, for errors signalled by the generated forms."
  (:clauses
   (expansion-shape "GET-SETF-EXPANSION returns temporaries and value forms of equal length, store variables, a storing form and an accessing form."
                    "CLHS 5.1.1.2")
   (fresh-variables "Each expansion uses new temporary and store variables."
                    "CLHS 5.1.1.2: the setf expander must produce new temporary and store variable names every time")
   (setf-value "SETF returns the new value."
               "CLHS 5.1.1.2: the storing form returns the store variables' values, the correct values for SETF to return")
   (read-after-write "Reading the place after storing a value gives that value."
                     "convention, implied by CLHS 5.1.1.2 (the storing form changes the value of the place)")
   (subforms-once "SETF and SHIFTF evaluate each subform of the place, and the new value form, exactly once."
                  "CLHS 5.1.1.1, rule 2")
   (value-after-place "The new value form is evaluated after the place's subforms."
                      "CLHS 5.1.1.1, rule 2: subforms of the macro call left to right")
   (expansion-order "The place's subforms are evaluated in the order of the expansion's value forms."
                    "CLHS 5.1.1.1, rule 1")
   (left-to-right "The place's subforms are evaluated left to right, as written."
                  "convention; CLHS 5.1.1.1 rule 1 requires it of standardized places")
   (shiftf "SHIFTF returns the place's old value and leaves the new one in it."
           "CLHS SHIFTF")
   (not-at-expansion "No subform is evaluated while the forms are being expanded."
                     "convention: subforms are code for run time")
   (runs "Reading and storing generated places signals no error."
         "precondition of the assay; use :ERRORS :DISCARD or narrower generators to relax it"))
  (unless (and (symbolp accessor) accessor)
    (error "~s is not a symbol naming an accessor." accessor))
  (unless lambda-list
    (error "The :SETF-PLACE touchstone needs :LAMBDA-LIST, the shape of a place form."))
  (dolist (name evaluated)
    (unless (member name (lambda-list-parameters lambda-list))
      (error "~s, listed in :EVALUATED, is not a parameter of ~s." name lambda-list)))
  (let ((places (call-generator accessor lambda-list :evaluated evaluated
                                                     :generators generators :reference t)))
    (values
     (cl-assay/gen:tuple places new-values)
     (lambda (input)
       (destructuring-bind (plan new) input
         (let* ((place (call-plan-form plan))
                (tags (call-plan-tags plan))
                (all (append (call-plan-values plan) (list new)))
                (value-form (instrument-reference :new-value (length (call-plan-values plan))))
                (shown (display-form place (coerce all 'simple-vector))))
           (labels ((run (form)
                      ;; Run FORM; an error is a RUNS violation or a discard.
                      (multiple-value-bind (values log error) (run-call form)
                        (when error
                          (when (typep error 'clause-violation) (error error))
                          (ecase errors
                            (:fail (violate 'runs "~s signalled ~a: ~a" (display-form form (coerce all 'simple-vector))
                                            (type-of error)
                                            (handler-case (princ-to-string error) (error () "?"))))
                            (:discard (discard))))
                        (values (first values) log)))
                    (check-log (log operator)
                      (let ((counts (loop for tag in (append tags '(:new-value))
                                          for n = (count tag log :key #'car :test #'equal)
                                          unless (= n 1) collect (list tag n))))
                        (when counts
                          (violate 'subforms-once "~a of ~s evaluated ~{~{~a ~d time~:p~}~^, ~} (each should be evaluated once)."
                                   operator shown counts)))
                      (dolist (entry log)
                        (when (eq (cdr entry) :expansion)
                          (violate 'not-at-expansion "~a of ~s evaluated ~a while expanding."
                                   operator shown (car entry))))
                      (let ((positions (loop for entry in log for i from 0
                                             when (member (car entry) tags :test #'equal) collect i))
                            (value-at (position :new-value log :key #'car)))
                        (when (and value-at positions (< value-at (reduce #'max positions)))
                          (violate 'value-after-place "~a of ~s evaluated the new value before the place's subforms."
                                   operator shown)))
                      (let ((order (%first-evaluations log tags)))
                        (multiple-value-bind (temps value-forms) (get-setf-expansion place)
                          (declare (ignore temps))
                          (let ((expected (remove-if-not (lambda (tag) (member tag order :test #'equal))
                                                         (%tags-in value-forms))))
                            (unless (equal (remove-if-not (lambda (tag) (member tag expected :test #'equal)) order)
                                           expected)
                              (violate 'expansion-order "~a of ~s evaluated the subforms in the order ~s; the expansion's value forms give ~s."
                                       operator shown order expected))))
                        (when (and left-to-right
                                   (not (equal order (remove-if-not (lambda (tag) (member tag order :test #'equal))
                                                                    tags))))
                          (violate 'left-to-right "~a of ~s evaluated the subforms in the order ~s, not as written, ~s."
                                   operator shown order tags)))))
             ;; The expansion itself.
             (let ((expansion (handler-case (multiple-value-list (get-setf-expansion place))
                                (error (e)
                                  (violate 'expansion-shape "GET-SETF-EXPANSION of ~s signalled ~a."
                                           shown (type-of e))))))
               (destructuring-bind (&optional temps vals stores store-form access-form) expansion
                 (declare (ignore store-form access-form))
                 (unless (and (= (length expansion) 5)
                              (listp temps) (every #'symbolp temps)
                              (listp vals) (= (length temps) (length vals))
                              (consp stores) (every #'symbolp stores))
                   (violate 'expansion-shape "GET-SETF-EXPANSION of ~s returned ~s." shown expansion))
                 (unless (= (length stores) 1)
                   (discard))
                 (multiple-value-bind (temps2 vals2 stores2) (get-setf-expansion place)
                   (declare (ignore vals2))
                   (let ((shared (intersection (append temps stores) (append temps2 stores2))))
                     (when shared
                       (violate 'fresh-variables "Two expansions of ~s both use ~s." shown shared))))))
             ;; SETF and read back; then read, SHIFTF and read back.  The
             ;; old value SHIFTF must return is read in the same copy of the
             ;; arguments, just before it: COPY may share objects it can't
             ;; copy (a hash table, a structure), which SETF has changed.
             (progn
               (with-arguments (all :copy copy)
                 (multiple-value-bind (result log) (run `(setf ,place ,value-form))
                   (check-log log "SETF")
                   (unless (funcall test result new)
                     (violate 'setf-value "(SETF ~s ~s) returned ~s." shown new result)))
                 (let ((now (run place)))
                   (unless (funcall test now new)
                     (violate 'read-after-write "After (SETF ~s ~s), the place reads ~s." shown new now))))
               (with-arguments (all :copy copy)
                 (let ((old (run place)))
                 (multiple-value-bind (result log) (run `(shiftf ,place ,value-form))
                   (check-log log "SHIFTF")
                   (unless (funcall test result old)
                     (violate 'shiftf "(SHIFTF ~s ~s) returned ~s; the place held ~s." shown new result old)))
                 (let ((now (run place)))
                   (unless (funcall test now new)
                     (violate 'shiftf "After (SHIFTF ~s ~s), the place reads ~s." shown new now))))))
             t)))))))

(defun check-place (accessor &rest options)
  "Assay ACCESSOR's places against the :SETF-PLACE touchstone; see ASSAY."
  (apply #'assay :setf-place accessor options))
