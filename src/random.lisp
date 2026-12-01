;;;; src/random.lisp — a small seedable PRNG (SplitMix64).
;;;;
;;;; Standard CL has no portable way to seed a RANDOM-STATE from an integer,
;;;; so trials draw from SplitMix64 instead.  The same seed gives the same
;;;; sequence on every implementation, so an assay can be replayed.  (The
;;;; same generator as the Project's cl-failpoints and cl-interleave.)

(in-package #:cl-assay)

(defstruct (prng (:constructor %make-prng (state)) (:copier nil))
  (state 0 :type (unsigned-byte 64)))

(defun make-prng (seed)
  "A generator seeded with the integer SEED."
  (check-type seed integer)
  (%make-prng (ldb (byte 64 0) seed)))

(declaim (inline %u64))
(defun %u64 (x) (ldb (byte 64 0) x))

(defun prng-next (prng)
  "Next 64-bit output of PRNG."
  (let ((z (setf (prng-state prng) (%u64 (+ (prng-state prng) #x9E3779B97F4A7C15)))))
    (setf z (%u64 (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
    (setf z (%u64 (* (logxor z (ash z -27)) #x94D049BB133111EB)))
    (logxor z (ash z -31))))

(defun prng-below (prng n)
  "An integer in [0, N) from PRNG, for a positive integer N.  For N above
2^64 several outputs are combined.  Uses MOD, so the bias is at most N/2^64
per 64-bit word."
  (check-type n (integer 1))
  (if (<= n #.(expt 2 64))
      (mod (prng-next prng) n)
      (let ((value 0))
        (loop repeat (ceiling (integer-length n) 64)
              do (setf value (logior (ash value 64) (prng-next prng))))
        (mod value n))))

(defun fresh-seed ()
  "A seed for an assay that wasn't given one, from the implementation's own
entropy (CLHS MAKE-RANDOM-STATE with T)."
  (random #.(expt 2 62) (make-random-state t)))
