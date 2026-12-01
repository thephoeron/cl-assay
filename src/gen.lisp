;;;; src/gen.lisp — the built-in generators (package CL-ASSAY/GEN).
;;;;
;;;; Each generator draws from a choice source so that choice 0 gives its
;;;; simplest value: integers shrink toward the member of their range
;;;; nearest zero, collections toward their minimum length, MEMBER and
;;;; ONE-OF toward their first alternative, characters toward #\a.

(in-package #:cl-assay/gen)

(defmacro %gen ((source size) name &body body)
  `(make-generator (lambda (,source ,size)
                     (declare (ignorable ,source ,size))
                     ,@body)
                   :name ,name))

(declaim (inline %draw %draw-integer %run))
(defun %draw (source n) (cl-assay::draw source n))
(defun %draw-integer (source low high) (cl-assay::draw-integer source low high))
(defun %run (generator source size) (cl-assay::generate generator source size))

;;; ------------------------------------------------------------------
;;; Constants and choices

(defun constant (value)
  "Always VALUE."
  (%gen (s z) (format nil "~s" value) value))

(defun member (&rest items)
  "One of ITEMS, shrinking toward the first."
  (assert items () "MEMBER needs at least one item.")
  (let ((items (coerce items 'simple-vector)))
    (%gen (s z) "member" (svref items (%draw s (length items))))))

(defun one-of (&rest generators)
  "A value from one of GENERATORS, shrinking toward the first."
  (assert generators () "ONE-OF needs at least one generator.")
  (let ((generators (coerce generators 'simple-vector)))
    (%gen (s z) "one-of"
      (%run (svref generators (%draw s (length generators))) s z))))

(defun boolean ()
  "NIL or T, shrinking toward NIL."
  (%gen (s z) "boolean" (/= 0 (%draw s 2))))

;;; ------------------------------------------------------------------
;;; Numbers

(defun integer (&optional low high)
  "An integer in [LOW, HIGH].  Either bound may be NIL.  Without bounds the
magnitude grows with the size, up to 64 bits; with one bound the other side
is limited the same way.  Shrinks toward the member of the range nearest
zero."
  (when (and low high) (assert (<= low high) () "Empty range [~a, ~a]." low high))
  (%gen (s z) (format nil "integer~@[ ~a~]~@[..~a~]" low high)
    (if (and low high)
        (%draw-integer s low high)
        (let* ((bits (%draw s (1+ (min 64 (max 1 z)))))
               (limit (1- (expt 2 bits))))
          (%draw-integer s
                         (or low (if high (- (min high 0) limit) (- limit)))
                         (or high (if low (+ (max low 0) limit) limit)))))))

(defun rational ()
  "A rational: an integer over a positive integer, both growing with the
size.  Shrinks toward 0."
  (let ((top (integer))
        (bottom (integer 1 nil)))
    (%gen (s z) "rational" (/ (%run top s z) (%run bottom s z)))))

(defun %float (format low high)
  (let ((whole (integer)))
    (%gen (s z) (format nil "~(~a~)~@[ ~a~]~@[..~a~]" format low high)
      (cond ((and low high)
             ;; Uniform steps from LOW to HIGH, shrinking toward LOW.
             (let ((k (%draw s (1+ (expt 2 24)))))
               (coerce (+ low (* (- high low) (/ k (expt 2 24)))) format)))
            (t
             (let* ((value (+ (%run whole s z)
                              (* (if (zerop (%draw s 2)) 1 -1)
                                 (/ (%draw s (expt 2 24)) (expt 2 24)))))
                    (value (coerce value format)))
               (cond ((and low (< value low)) (coerce low format))
                     ((and high (> value high)) (coerce high format))
                     (t value))))))))

(defun single-float (&optional low high)
  "A single-float.  With both bounds, evenly spaced over [LOW, HIGH] and
shrinking toward LOW; otherwise an integer part growing with the size plus a
fraction, shrinking toward 0.0, clamped to a single bound if given.  No
infinities or NaNs, which ANSI CL doesn't define."
  (%float 'cl:single-float low high))

(defun double-float (&optional low high)
  "A double-float; see SINGLE-FLOAT."
  (%float 'cl:double-float low high))

;;; ------------------------------------------------------------------
;;; Characters, strings, symbols

(defparameter *standard-characters*
  (concatenate 'cl:string
               "abcdefghijklmnopqrstuvwxyz"
               "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
               "0123456789 "
               "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~"
               (cl:string #\Newline))
  "The 96 standard characters (CLHS 2.1.3), simplest first.")

(defun character (&key (standard nil))
  "A character, shrinking toward #\\a.  Mostly standard characters; unless
STANDARD is true, sometimes any character whose code is below
CHAR-CODE-LIMIT (and below #x10000)."
  (let ((n (length *standard-characters*)))
    (%gen (s z) (if standard "standard-character" "character")
      (if (or standard (/= 7 (%draw s 8)))
          (char *standard-characters* (%draw s n))
          (or (code-char (%draw s (min char-code-limit #x10000)))
              #\a)))))

(defun %collection (element s z min max length)
  "A list of values of ELEMENT.  Each element after the first MIN is
preceded by a continuation choice (0 stops), so deleting an element's
choices shortens the collection."
  (if length
      (loop repeat length collect (%run element s z))
      (let ((average (1+ (max 1 (floor z 4)))))
        (loop for i from 0
              while (or (< i min)
                        (and (or (null max) (< i max))
                             (/= 0 (%draw s average))))
              collect (%run element s z)))))

(defun list-of (element &key (min-length 0) max-length length)
  "A list of values of the generator ELEMENT: exactly LENGTH long if given,
otherwise between MIN-LENGTH and MAX-LENGTH (no upper bound if NIL), about a
quarter of the size long on average.  Shrinks toward shorter lists of
simpler elements."
  (%gen (s z) "list-of" (%collection element s z min-length max-length length)))

(defun vector-of (element &key (min-length 0) max-length length)
  "A simple vector; see LIST-OF."
  (%gen (s z) "vector-of"
    (coerce (%collection element s z min-length max-length length) 'simple-vector)))

(defun string (&key (min-length 0) max-length length (element (character)))
  "A string of characters from the generator ELEMENT; see LIST-OF."
  (%gen (s z) "string"
    (coerce (%collection element s z min-length max-length length) 'cl:string)))

(defparameter *symbols*
  #(nil t foo bar baz car list cl:string quote lambda)
  "Symbols SYMBOL draws from.  Fixed, so nothing is interned while
generating.  (FOO, BAR and BAZ are in CL-ASSAY/GEN.)")

(defparameter *keywords* #(:a :b :c :key :test :start :end :foo)
  "Keywords KEYWORD draws from.")

(defun symbol ()
  "A symbol from a fixed set (NIL, T, a few CL symbols and three of this
package's own), shrinking toward NIL."
  (%gen (s z) "symbol" (svref *symbols* (%draw s (length *symbols*)))))

(defun keyword ()
  "A keyword from a fixed set, shrinking toward :A."
  (%gen (s z) "keyword" (svref *keywords* (%draw s (length *keywords*)))))

;;; ------------------------------------------------------------------
;;; Structure

(defun tuple (&rest generators)
  "A list with one value from each of GENERATORS, in order."
  (%gen (s z) "tuple" (loop for g in generators collect (%run g s z))))

(defun cons-of (car-generator cdr-generator)
  "A cons of a value from each generator."
  (%gen (s z) "cons-of" (cons (%run car-generator s z) (%run cdr-generator s z))))

(defun map (function &rest generators)
  "FUNCTION applied to one value from each of GENERATORS."
  (%gen (s z) "map" (apply function (loop for g in generators collect (%run g s z)))))

(defun bind (generator function)
  "Draw a value from GENERATOR, call FUNCTION on it to get a second
generator, and draw from that."
  (%gen (s z) "bind" (%run (funcall function (%run generator s z)) s z)))

(defun such-that (predicate generator &key (tries 100))
  "A value from GENERATOR satisfying PREDICATE, trying up to TRIES times;
after that, the input is discarded (GENERATOR-EXHAUSTED)."
  (let (self)
    (setf self
          (%gen (s z) "such-that"
            (loop repeat tries
                  do (let ((value (%run generator s z)))
                       (when (funcall predicate value)
                         (return value)))
                  finally (error 'generator-exhausted :generator self))))
    self))

(defun sized (function)
  "A generator chosen by calling FUNCTION on the current size."
  (%gen (s z) "sized" (%run (funcall function z) s z)))

(defun any (&key (depth 2))
  "Common Lisp data: integers, ratios, double-floats, characters, strings,
symbols, keywords, and (up to DEPTH levels deep) lists and vectors of
these.  Shrinks toward 0."
  (let ((atoms (one-of (integer) (rational) (double-float) (character) (string)
                       (symbol) (keyword))))
    (labels ((level (d)
               (if (<= d 0)
                   atoms
                   (let ((inner (level (1- d))))
                     (one-of atoms (list-of inner) (vector-of inner))))))
      (level depth))))
