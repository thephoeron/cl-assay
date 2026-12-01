;;;; src/choices.lisp — choice sequences.
;;;;
;;;; Every generator gets its randomness by drawing bounded integers from a
;;;; CHOICE-SOURCE.  The source records each draw, so a generated value is
;;;; fully described by the sequence of choices that produced it, and can be
;;;; rebuilt by replaying that sequence.  Shrinking then works on the
;;;; choice sequence rather than on values: delete choices, lower them, and
;;;; replay the generator.  Generators are written so that smaller choices
;;;; give simpler values (choice 0 is always the simplest), which makes this
;;;; shrink any generator, including ones built with MAP, BIND and
;;;; SUCH-THAT, with no per-type shrinker.  This is the approach of
;;;; Hypothesis (MacIver, Hatfield-Dodds and others; "Test-Case Reduction
;;;; via Test-Case Generation", ECOOP 2020).

(in-package #:cl-assay)

(defvar *max-choices* 10000
  "The most choices one generated input may draw.  An input that needs more
is discarded, as if a SUCH-THAT had given up.")

(define-condition overrun (error) ()
  (:documentation "Signalled inside generation when an input would draw more
than *MAX-CHOICES* choices.  Caught by the runner, which discards the
input."))

(defstruct (choice-source (:constructor %make-choice-source) (:copier nil))
  "Where a generator's choices come from: a PRNG, or a recorded prefix
replayed first (after which every choice is 0)."
  (prng nil)
  (prefix #() :type simple-vector)
  (index 0 :type (integer 0))
  (record (make-array 16 :adjustable t :fill-pointer 0) :type vector))

(defun make-random-source (prng)
  "A source drawing fresh choices from PRNG."
  (%make-choice-source :prng prng))

(defun make-replay-source (choices)
  "A source that replays the sequence CHOICES, then draws 0 for ever."
  (%make-choice-source :prefix (coerce choices 'simple-vector)))

(defun source-choices (source)
  "The choices drawn from SOURCE so far, as a fresh simple vector."
  (coerce (choice-source-record source) 'simple-vector))

(defun draw (source n)
  "Draw a choice in [0, N) from SOURCE, for a positive integer N, and record
it.  When replaying, a recorded choice too large for N is clamped to N-1, and
past the end of the prefix every choice is 0."
  (check-type n (integer 1))
  (let ((record (choice-source-record source)))
    (when (>= (fill-pointer record) *max-choices*)
      (error 'overrun))
    (let* ((index (choice-source-index source))
           (prefix (choice-source-prefix source))
           (choice (cond ((< index (length prefix)) (min (svref prefix index) (1- n)))
                         ((choice-source-prng source) (prng-below (choice-source-prng source) n))
                         (t 0))))
      (setf (choice-source-index source) (1+ index))
      (vector-push-extend choice record)
      choice)))

(defun draw-integer (source low high)
  "Draw an integer in [LOW, HIGH] that shrinks toward ORIGIN, the member of
the range nearest zero.  The distance from ORIGIN is drawn first, then (if
the range extends both ways that far) the side, 0 meaning above.  So
lowering the first choice never moves the integer away from ORIGIN, which
lets the shrinker binary-search it."
  (assert (<= low high) (low high) "Empty integer range [~a, ~a]." low high)
  (let* ((origin (max low (min high 0)))
         (up (- high origin))
         (down (- origin low))
         (distance (draw source (1+ (max up down)))))
    (cond ((zerop distance) origin)
          ((> distance up) (- origin distance))
          ((> distance down) (+ origin distance))
          ((zerop (draw source 2)) (+ origin distance))
          (t (- origin distance)))))
