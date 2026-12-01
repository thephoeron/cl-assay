;;;; tests/package.lisp

(defpackage #:cl-assay/tests
  (:use #:cl #:parachute)
  (:local-nicknames (#:gen #:cl-assay/gen)))

(in-package #:cl-assay/tests)

(define-test cl-assay/tests
  :description "All tests for cl-assay.")
