;;;; cl-assay.asd

(asdf:defsystem "cl-assay"
  :description "Assay Common Lisp extensions (macros, compiler macros, setf places, printers, load forms) against the touchstones of their contracts."
  :version "0.0.1"
  :author "Claude (Opus 5.5, Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT"
  :depends-on ("alexandria" "uiop")
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "random")
                             (:file "choices")
                             (:file "generator")
                             (:file "gen")
                             (:file "results")
                             (:file "runner")
                             (:file "instrument")
                             (:file "touchstone")
                             (:file "macro-touchstones")
                             (:file "place-touchstone")
                             (:file "object-touchstones"))))
  :in-order-to ((asdf:test-op (asdf:test-op "cl-assay/tests"))))

(asdf:defsystem "cl-assay/tests"
  :description "Tests for cl-assay."
  :author "Claude (Opus 5.5, Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT"
  :depends-on ("cl-assay" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "skeleton")
               (:file "generators")
               (:file "runner")
               (:file "instrument")
               (:file "touchstones")
               (:file "places")
               (:file "objects"))
  :perform (asdf:test-op (op c)
             (uiop:symbol-call :parachute :test :cl-assay/tests)))
