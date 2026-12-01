;;;; src/package.lisp

(defpackage #:cl-assay
  (:nicknames #:assay)
  (:use #:cl)
  (:documentation "Property tests for the contracts of Common Lisp's extension points.

A TOUCHSTONE is a named contract: a set of law clauses with the CLHS
sections they come from.  To ASSAY a subject (a macro, a compiler macro,
a SETF place, a class's printer or load form) is to run a touchstone
against it on generated inputs.  A passing assay returns a HALLMARK, a
record of what was tested and how; a failing one returns a shrunk
counterexample.")
  ;; Exports are added step by step, as each part is implemented.
  (:export
   ;; Generators (the generators themselves are in CL-ASSAY/GEN)
   #:generator #:generator-p #:generator-name #:make-generator #:generate-sample
   #:generator-exhausted
   ;; Running properties
   #:check-property
   #:*default-trials* #:*default-max-size* #:*default-max-shrinks* #:*max-choices*
   ;; Results
   #:assay-result #:hallmark #:counterexample
   #:result-passed-p #:result-touchstone #:result-subject #:result-trials
   #:result-discards #:result-seed #:result-max-size #:result-implementation
   #:result-elapsed
   #:counterexample-input #:counterexample-original-input #:counterexample-shrinks
   #:counterexample-condition #:counterexample-reason #:counterexample-choices
   #:counterexample-size
   #:print-result
   #:assay-failed #:assay-failed-result #:assert-hallmark #:equivalent
   ;; Instrumentation
   #:with-evaluation-log #:instrument-form #:run-call
   #:check-evaluations #:describe-violation
   #:lambda-list-parameters
   #:call-generator #:call-plan #:call-plan-p #:call-plan-form #:call-plan-tags
   #:call-plan-arguments #:call-plan-values #:body-parameters
   #:instrument-reference #:with-arguments #:display-form
   ;; Touchstones and assays
   #:define-touchstone #:assay #:find-touchstone #:list-touchstones
   #:describe-touchstone #:touchstone #:touchstone-p #:touchstone-name
   #:touchstone-documentation #:touchstone-clauses
   #:violate #:discard #:clause-violation #:violation-clause #:violation-message
   #:discard-input #:counterexample-clause #:result-warnings
   ;; The macro touchstones
   #:check-macro #:capture-warnings #:check-compiler-macro
   ;; The place touchstone
   #:check-place
   ;; The object touchstones
   #:check-readable-printing #:check-load-form))

(defpackage #:cl-assay/gen
  (:nicknames #:assay/gen)
  (:use #:cl)
  (:shadow #:integer #:rational #:single-float #:double-float
           #:character #:string #:map #:member #:symbol #:keyword #:boolean)
  (:import-from #:cl-assay
                #:make-generator #:generator-exhausted)
  (:documentation "Generators for CL-ASSAY.  Several names shadow CL symbols
(INTEGER, RATIONAL, SINGLE-FLOAT, DOUBLE-FLOAT, CHARACTER, STRING, MAP,
MEMBER, SYMBOL, KEYWORD, BOOLEAN), so use
the package through a local nickname, e.g. (:local-nicknames (#:gen
#:cl-assay/gen)), rather than :USE it.")
  (:export
   #:constant #:member #:one-of #:boolean
   #:integer #:rational #:single-float #:double-float
   #:character #:string #:symbol #:keyword
   #:list-of #:vector-of #:tuple #:cons-of
   #:map #:bind #:such-that #:sized #:any))
