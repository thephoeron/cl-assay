# cl-assay

Property tests for the contracts of Common Lisp's own extension points.

The standard lets a library extend the language: macros, compiler macros, `setf` places, `print-object` methods and `make-load-form` methods. Each comes with a contract, partly written in the HyperSpec and partly community convention:

- a macro evaluates its argument forms once, in order;
- a compiler macro agrees with its function;
- a place obeys the rules of CLHS 5.1.1;
- printing readably gives text that reads back;
- a load form rebuilds an equivalent object.

Ordinary unit tests call the function. They rarely test the extension against its contract, so these defects usually reach users first: a `once-only` bug shows up only when someone passes `(incf i)`, and a compiler macro that disagrees with its function shows up only at some compiled call site.

`cl-assay` knows these contracts. You name a macro, function, accessor or class and say how to generate its inputs. It runs many random trials, shrinks any failure to a small counterexample, and tells you which clause of which contract failed and where that clause comes from in the standard. It plays the role that "lawful instance" checkers such as Haskell's `quickcheck-classes` play for type classes, but for CL's extension protocols.

The library's vocabulary comes from metallurgy:

- **Touchstone:** a named contract, made of clauses, each with its source.
- **Assay:** running a touchstone against a subject on generated inputs.
- **Hallmark:** what a passing assay returns. A failing assay returns a **counterexample**.

## Quick start

```lisp
(ql:quickload "cl-assay")

(defpackage #:demo
  (:use #:cl)
  (:local-nicknames (#:gen #:cl-assay/gen)))
(in-package #:demo)

(defmacro square (x) `(* ,x ,x))

(assay:print-result
 (assay:check-macro 'square :lambda-list '(x) :evaluated '(x)
                            :generators (list 'x (gen:integer))
                            :seed 1))
```

```text
Counterexample: macro-arguments SQUARE
  Input: #<CL-ASSAY:CALL-PLAN (SQUARE <X 0>)>
  (shrunk in 2 steps from #<CL-ASSAY:CALL-PLAN (SQUARE <X 1>)>)
  Clause: once
  Failure: X was evaluated 2 times.
  1 trial, sizes up to 100, seed 1
  SBCL 2.6.11, 0.00 s
```

The fix binds the argument once:

```lisp
(defmacro square (x)
  (let ((v (gensym "X")))
    `(let ((,v ,x)) (* ,v ,v))))

(assay:print-result
 (assay:check-macro 'square :lambda-list '(x) :evaluated '(x)
                            :generators (list 'x (gen:integer))
                            :seed 1))
```

```text
Hallmark: macro-arguments SQUARE
  100 trials, sizes up to 100, seed 1
  SBCL 2.6.11, 0.02 s
```

An argument shown as `<X 0>` is an *instrumented form*: it records each time it is evaluated, then returns the generated value 0. Every result records its seed, so `:seed 1` reproduces a run exactly. Without `:seed`, a fresh seed is chosen and printed.

## In a test suite

Results are objects, so they work with any test framework. `result-passed-p` is a predicate. `assert-hallmark` returns a hallmark and signals `assay-failed` for a counterexample; the condition's report is the printed counterexample.

```lisp
(ql:quickload "parachute" :silent t)

(defstruct (interval (:constructor interval (low high))
                     (:constructor make-interval))
  low high)

(defmethod make-load-form ((i interval) &optional environment)
  (make-load-form-saving-slots i :environment environment))

(defun intervals ()
  (gen:map (lambda (a b) (interval (min a b) (max a b)))
           (gen:integer) (gen:integer)))

(parachute:define-test interval-contracts
  (parachute:true
   (assay:result-passed-p (assay:check-load-form 'interval :instances (intervals))))
  (parachute:finish
   (assay:assert-hallmark
    (assay:check-readable-printing 'interval :instances (intervals) :check-return nil))))

(parachute:test 'interval-contracts)
```

(`:check-return nil` is explained under [Implementation behaviour](#implementation-behaviour).)

## The touchstones

There are five built-in touchstones, each with a shorthand function. `(assay:assay :touchstone subject options...)` is the general form; `(assay:describe-touchstone :setf-place)` prints a touchstone's documentation and clauses with their sources.

Every touchstone accepts the runner options `:trials` (default 100), `:seed`, `:max-size` (default 100), `:max-shrinks` (default 1,000) and `:max-discards` (default ten times the trials).

Each clause's source is either a CLHS section or the word "convention". A convention is something the standard leaves to the subject's documentation; it is on by default and can be turned off by an option.

### `:macro-arguments` — `check-macro`

```lisp
(defmacro with-timing ((&key (stream '*trace-output*)) &body body)
  `(let ((start (get-internal-real-time)))
     (multiple-value-prog1 (progn ,@body)
       (format ,stream "~&~d ticks~%" (- (get-internal-real-time) start)))))

(assay:print-result
 (assay:check-macro 'with-timing
                    :lambda-list '((&key stream) &body body)
                    :evaluated '(stream body)
                    :generators (list 'stream (gen:constant (make-broadcast-stream)))
                    :seed 1))
```

```text
Counterexample: macro-arguments WITH-TIMING
  Input: #<CL-ASSAY:CALL-PLAN (WITH-TIMING (:STREAM
                                            <STREAM #<BROADCAST-STREAM {…}>>)
                                <(BODY 0) NIL>)>
  …
  Clause: left-to-right
  Failure: Arguments were evaluated in the order ((BODY 0) STREAM), not (STREAM (BODY 0)).
  7 trials, sizes up to 100, seed 1
  SBCL 2.6.11, 0.03 s
  Warning: Variable capture: a body form passed to WITH-TIMING sees the expansion's binding of START, not the caller's.
```

You describe the call's shape by the macro's own lambda list (CLHS 3.4.4), and name the parameters that the macro's documentation says are evaluated. The lambda list can include `&optional`, `&rest`/`&body`, `&key` and nested patterns. Generated calls supply optionals as a prefix and keys in random orders. Parameters not listed in `:evaluated` are left alone, because many macros inspect their argument forms: a symbol, a lambda list, a constant.

What the options do:

- **`:generators`** gives a generator of values per parameter. The default is any data.
- **`:once`** is `t` (each argument exactly once), `:at-most` (for macros that stop early, such as `and`), or a list of the parameters that must be evaluated exactly once.
- **`:left-to-right`** (default true) and **`:at-expansion`** (default `:forbid`) turn those checks on and off.
- **`:errors :discard`** skips inputs whose calls signal errors, instead of failing on them.
- **`:capture nil`** turns off the capture check.

| Clause | Checks | Source |
|---|---|---|
| `once` | Each evaluated argument is evaluated exactly once (or at most once) | convention: the macro's documentation |
| `left-to-right` | Arguments are evaluated in the order they appear | convention; CLHS 3.1.2.1.2.3 requires it of function forms |
| `not-at-expansion` | No argument is evaluated while the call is expanded or compiled | convention |
| `runs` | Generated calls expand and run without error | precondition of the assay |

Variable capture is reported as a warning, not a failure. For each variable the expansion binds, the assay binds the same variable around the call and passes a body form that reports which binding it sees. Function names bound by `flet`, `labels` or `macrolet` are reported as possible capture without being tested.

### `:compiler-macro` — `check-compiler-macro`

```lisp
(defun all-positive-p (&rest numbers) (every #'plusp numbers))

(define-compiler-macro all-positive-p (&rest forms)
  `(and ,@(loop for f in forms collect `(plusp ,f))))

(assay:print-result
 (assay:check-compiler-macro 'all-positive-p
                             :arguments (gen:list-of (gen:integer -5 5))
                             :seed 1))
```

```text
Counterexample: compiler-macro ALL-POSITIVE-P
  Input: (0 0)
  (shrunk in 6 steps from (-3 -5 4 -2 -5 4))
  Clause: argument-evaluation
  Failure: 1 was never evaluated. (Arguments are numbered from 0.)
  9 trials, sizes up to 100, seed 1
  SBCL 2.6.11, 0.07 s
```

The values agree, but the `and` stops at the first non-positive number. A function evaluates all its argument forms, so with side-effecting arguments the compiled call and the function behave differently.

The options:

- **`:arguments`** (required) is a generator of argument lists.
- **`:test`** compares results, value by value; the default is `equivalent`. An error on both sides counts as agreement.
- **`:copy`** copies each argument list before use. The default copies conses, vectors and strings, so a destructive function can't spoil the comparison.
- **`:check-evaluation nil`** skips the `argument-evaluation` clause.

The function's own result always comes from `apply` on its `fdefinition`, which no compiler macro can affect.

| Clause | Checks | Source |
|---|---|---|
| `direct-expansion` | The compiler macro function, called directly on `(name 'arg ...)`, gives the function's result | CLHS 3.2.2.1.1 |
| `funcall-form` | The same for `(funcall #'name 'arg ...)` | CLHS 3.2.2.1.1, `define-compiler-macro` |
| `compiled-call` | A compiled call with literal arguments agrees | CLHS 3.2.2.1.1 |
| `compiled-call-with-variables` | A compiled call with arguments in variables agrees | CLHS 3.2.2.1.1 |
| `non-constant-arguments` | An expansion with non-constant argument forms agrees | CLHS 3.2.2.1.1 |
| `argument-evaluation` | Argument forms are evaluated once each, left to right, at run time | CLHS 3.1.2.1.2.3 with 3.2.2.1.1 |
| `form-unmodified` | The compiler macro function doesn't modify its form | CLHS 3.2.2.1.1 (undefined if it does) |

The standard doesn't say in so many words that a compiler macro must agree with its function. It does say compiler macros are optimization advice that an implementation may ignore (3.2.2.1.1). So a compiler macro that disagrees makes a program's meaning depend on the implementation, and that is the reading these clauses rest on. The `direct-expansion` clause doesn't depend on whether the host applies compiler macros at all, so it is meaningful on every implementation.

### `:setf-place` — `check-place`

```lisp
(defun cell (vector i) (svref vector i))
(defsetf cell (vector i) (new)
  `(progn (setf (svref ,vector ,i) ,new) nil))

(assay:print-result
 (assay:check-place 'cell :lambda-list '(vector i) :evaluated '(vector i)
                          :generators (list 'vector (gen:vector-of (gen:integer) :length 3)
                                            'i (gen:integer 0 2))
                          :new-values (gen:integer)
                          :seed 1))
```

```text
Counterexample: setf-place CELL
  Input: (#<CL-ASSAY:CALL-PLAN (CELL <VECTOR #(0 0 0)> <I 0>)> 0)
  (shrunk in 4 steps from (#<CL-ASSAY:CALL-PLAN (CELL <VECTOR #(1 1 1)> <I 1>)>
                           0))
  Clause: setf-value
  Failure: (SETF (CELL <VECTOR #(0 0 0)> <I 0>) 0) returned NIL.
  1 trial, sizes up to 100, seed 1
  SBCL 2.6.11, 0.00 s
```

A place form is described like a macro call, and `:new-values` generates the values stored. Each trial checks the expansion, then stores with `setf` and reads back, then stores with `shiftf` and reads back. Each stage gets its own copy of the arguments, made by `:copy`. The default copier copies conses, vectors and strings; hash tables and structures are shared between stages.

Argument values are passed by reference at run time, not as quoted literals, because modifying a literal is undefined (CLHS 3.7.1). Other options: `:test` (default `equivalent`), `:left-to-right` and `:errors`.

| Clause | Checks | Source |
|---|---|---|
| `expansion-shape` | `get-setf-expansion` returns five well-formed values | CLHS 5.1.1.2 |
| `fresh-variables` | Each expansion uses new temporary and store variables | CLHS 5.1.1.2 |
| `setf-value` | `setf` returns the new value | CLHS 5.1.1.2 |
| `read-after-write` | Reading after storing gives the stored value | convention, implied by 5.1.1.2 |
| `subforms-once` | `setf` and `shiftf` evaluate each subform and the value form exactly once | CLHS 5.1.1.1, rule 2 |
| `value-after-place` | The value form is evaluated after the place's subforms | CLHS 5.1.1.1, rule 2 |
| `expansion-order` | Subforms are evaluated in the order of the expansion's value forms | CLHS 5.1.1.1, rule 1 |
| `left-to-right` | Subforms are evaluated left to right as written | convention; 5.1.1.1 requires it only of standardized places |
| `shiftf` | `shiftf` returns the old value and leaves the new one | CLHS `shiftf` |
| `not-at-expansion` | No subform is evaluated while expanding | convention |
| `runs` | Reading and storing signal no error | precondition of the assay |

CLHS 5.1.1.1 requires left-to-right evaluation only of the places the standard defines. A place defined with `defsetf` or `define-setf-expander` evaluates its subforms in whatever order its expansion gives. So `expansion-order` is the law, and `left-to-right` is a convention you can turn off with `:left-to-right nil`.

### `:readable-printing` — `check-readable-printing`

```lisp
(defstruct (span (:constructor span (low high))) low high)

(assay:print-result
 (assay:check-readable-printing 'span
   :instances (gen:map (lambda (a b) (span (min a b) (max a b)))
                       (gen:integer) (gen:integer))
   :seed 1))
```

```text
Counterexample: readable-printing SPAN
  Input: #S(SPAN :LOW 0 :HIGH 0)
  (shrunk in 3 steps from #S(SPAN :LOW 1 :HIGH 1))
  Clause: reads-back
  Failure: #S(SPAN :LOW 0 :HIGH 0) printed readably as "#S(DEMO::SPAN :LOW 0 :HIGH 0)", which reads back with SIMPLE-READER-ERROR: The SPAN structure does not have a default constructor. …
  1 trial, sizes up to 100, seed 1
  SBCL 2.6.11, 0.00 s
```

`#S` syntax needs a standard constructor (CLHS 2.4.8.13), and this structure has only a BOA constructor.

Each trial does three things:

- It prints with `prin1` and `princ` normally.
- It prints readably under `with-standard-io-syntax`, in `:package` (default `CL-USER`), first with `*read-eval*` true and then false.
- It reads the text back and compares the result with `:test`.

The default `:test` is `equivalent`, using `equalp` for structures. A standard class needs its own `:test`, because the standard leaves similarity of standard objects to the application (CLHS 3.2.4.2.2). Two more options: `:allow-not-readable nil` makes signalling `print-not-readable` a failure, for classes meant to print readably; `:check-return nil` skips `returns-object`.

| Clause | Checks | Source |
|---|---|---|
| `reads-back` | Text printed readably reads back without error | CLHS `*print-readably*` |
| `similar` | The object read back is similar, by `:test` | CLHS `*print-readably*`, `print-object` |
| `not-readable-condition` | An object that can't print readably signals `print-not-readable`, not another error | CLHS `*print-readably*` |
| `prints-readably` | The object prints readably (only with `:allow-not-readable nil`) | the class's documentation |
| `no-read-eval` | With `*read-eval*` false, the text doesn't need `#.` | CLHS `*print-readably*` |
| `returns-object` | `print-object` returns its object | CLHS `print-object` |
| `prints-normally` | `prin1` and `princ` don't signal when not printing readably | convention |

### `:load-form` — `check-load-form`

```lisp
(assay:print-result
 (assay:check-load-form 'interval :instances (intervals) :seed 1))
```

```text
Hallmark: load-form INTERVAL
  100 trials, sizes up to 100, seed 1
  SBCL 2.6.11, 0.10 s
```

Each trial writes a temporary file holding `(list x x)` with the instance `x` as a literal; the literal is inserted at macroexpansion time, so no `#.` is needed. The assay then runs `compile-file` and `load` on it, and checks two things: both elements are equivalent to `x` by `:test`, and they are one object. Without a `make-load-form` method, the same structure fails `externalizable`. A generator of self-referencing instances exercises the initialization form; give it a `:test` that can compare circular objects.

| Clause | Checks | Source |
|---|---|---|
| `externalizable` | `compile-file` accepts the instance as a literal | CLHS 3.2.4.4, `make-load-form` |
| `loads` | The compiled file loads without error | CLHS `make-load-form` |
| `equivalent` | The loaded object is equivalent, by `:test` | CLHS `make-load-form` |
| `identity-preserved` | An object appearing twice in one file loads as one object | CLHS 3.2.4.4 |

## Generators

Generators live in the package `cl-assay/gen`. It shadows eleven CL names (`integer`, `string`, `map`, `member` and others), so use it through a local nickname, as in the examples, rather than `:use`.

| Kind | Generators |
|---|---|
| Atoms | `constant`, `member`, `boolean`, `integer`, `rational`, `single-float`, `double-float`, `character`, `string`, `symbol`, `keyword` |
| Collections | `list-of`, `vector-of`, `tuple`, `cons-of` |
| Combinators | `one-of`, `map`, `bind`, `such-that`, `sized` |
| Data | `any` (nested Lisp data) |

`assay:generate-sample` shows what a generator produces:

```lisp
(assay:generate-sample (gen:list-of (gen:integer 0 9)) :seed 1)
```

```text
((9) (1 5) NIL (7 4 6 5 4) (4) (3 9 1 6) (6) (3) (4 9 8 2) (9 2 8))
```

Shrinking works on the sequence of random choices a generator made, as in Hypothesis, rather than on the values. So any generator shrinks, including ones built with `map`, `bind` and `such-that`, with no shrinker to write. Generators are written so that the choice 0 gives the simplest value. Floats never include infinities or NaNs, which ANSI CL doesn't define. Symbols come from fixed sets, so generating them interns nothing.

## Your own touchstones

`define-touchstone` takes a docstring, the clauses (each a name, a description and a source), and a body. The body returns a generator and a property; the property fails a clause by calling `violate`, and can call `discard` to skip an input it doesn't apply to.

```lisp
(assay:define-touchstone :idempotent
    (function &key (arguments (gen:any)) (test #'assay:equivalent))
  "Applying FUNCTION twice gives the same result as applying it once."
  (:clauses (idempotent "(f (f x)) is equivalent to (f x)." "the function's documentation"))
  (values arguments
          (lambda (x)
            (let ((once (funcall function x)))
              (unless (funcall test (funcall function once) once)
                (assay:violate 'idempotent "f(~s) is ~s, but f of that is ~s."
                               x once (funcall function once)))
              t))))

(assay:print-result (assay:assay :idempotent #'1+ :arguments (gen:integer) :seed 1))
```

```text
Counterexample: idempotent #<FUNCTION 1+>
  Input: 0
  (shrunk in 2 steps from 1)
  Clause: idempotent
  Failure: f(0) is 1, but f of that is 2.
  1 trial, sizes up to 100, seed 1
  SBCL 2.6.11, 0.00 s
```

A `(:defaults :trials 25)` form after the clauses sets default runner options for a touchstone whose trials are slow. For a one-off property, `assay:check-property` takes a generator and a predicate directly.

The pieces the built-in touchstones use are exported too: `instrument-form`, `instrument-reference`, `with-evaluation-log`, `run-call`, `check-evaluations` and `call-generator`.

## Implementation behaviour

`cl-assay` follows the standard first. Where an implementation's own behaviour departs from the standard, the clause still follows the standard, and the departure is documented here and in the clause's docstring. So far only SBCL has been tested.

**SBCL 2.6.11: `print-object` return values.** The CLHS gives the syntax `print-object object stream => object`. SBCL's own methods return something else: NIL for structures, standard objects and conditions, and other non-object values for strings and symbols. So a class that inherits SBCL's method fails `returns-object` on SBCL. That is why the `interval` structure above, which prints readably, needs `:check-return nil`:

```lisp
(assay:print-result
 (assay:check-readable-printing 'interval :instances (intervals) :seed 1))
```

```text
Counterexample: readable-printing INTERVAL
  Input: #S(INTERVAL :LOW 0 :HIGH 0)
  (shrunk in 3 steps from #S(INTERVAL :LOW 1 :HIGH 1))
  Clause: returns-object
  Failure: PRINT-OBJECT returned NIL, not the object.
  1 trial, sizes up to 100, seed 1
  SBCL 2.6.11, 0.00 s
```

A method that ends in `print-unreadable-object` has the same problem, because `print-unreadable-object` returns NIL; end the method with the object instead.

**SBCL 2.6.11: structures with only BOA constructors.** Under `*print-readably*`, SBCL prints such a structure as `#S(...)`. The reader can't read that back, since `#S` needs a standard constructor (CLHS 2.4.8.13). I read the `*print-readably*` entry as requiring `print-not-readable` here, so I think this is a deviation, but I'm not certain; the `span` example above shows it as a `reads-back` failure.

**Other SBCL behaviour the assays depend on, all permitted by the standard:**

- SBCL applies compiler macros under `compile` to plain calls and to `(funcall #'name ...)` forms, and not under a `notinline` declaration. On an implementation that never applies compiler macros, the `compiled-call` clauses would pass trivially; `direct-expansion`, `funcall-form` and `argument-evaluation` still test the compiler macro itself.
- A `make-load-form` method whose creation form depends on its own object breaks the rule that creation forms have no circular dependencies. On SBCL, `compile-file` then recurses until the control stack is exhausted. The assay catches the `storage-condition` and reports `externalizable`; SBCL prints "Control stack guard page" messages while this happens.

## What it has found

Running it on real code (the development notes have the details) found these:

- **alexandria `length=` and serapeum `in`:** each has a compiler macro whose expansion stops early, leaving argument forms unevaluated that the function would evaluate (`argument-evaluation`).
- **FSet:** sets and maps print under `*print-readably*` in `#{ }` syntax, which needs FSet's own readtable (`reads-back`).
- **Our own libraries:** several `print-object` methods in the Random Lisp Libraries project return NIL (`returns-object`), and one ignores `*print-readably*`.

It also found a bug in its own `setf` place check, which is fixed.

## Limitations

- **Evidence, not proof.** The contracts are tested on generated inputs, so a hallmark means "no counterexample found in these trials".
- **You declare what is evaluated.** Which macro arguments are evaluated is a fact about the macro's documentation, so you have to declare it; the library can't infer it.
- **No place-valued arguments.** Generated arguments are instrumented forms, which aren't places. So macros whose arguments must be places, like modify macros or alexandria's `assoc-value`, can't be assayed by `:macro-arguments` yet.
- **Single-value places only.** `:setf-place` assays places with one store variable; others are discarded.
- **Capture checking misses some bindings.** It doesn't macroexpand inside the expansion, so bindings made by inner macros are missed. Symbols in `COMMON-LISP` are skipped, and function-name capture is a heuristic.
- **`:load-form` writes files.** It writes and deletes a temporary file per trial, in UIOP's temporary directory (about 1 ms a trial on SBCL here).
- **One thread.** Assays run in the calling thread and aren't meant to be run concurrently.

## Portability

The library is standard Common Lisp plus `alexandria` and `uiop`, with no implementation-specific code. It has been tested on SBCL 2.6.11 only, with Quicklisp dist 2026-11-29. The tests use [Parachute](https://shinmera.github.io/parachute/).

## Running the tests

```lisp
(asdf:test-system "cl-assay")
```

On SBCL 2.6.11, 770 checks in 49 tests pass.

## Prior art

- **Haskell:** `quickcheck-classes` and `checkers` test type-class instances against their laws; this library does the same for CL's extension protocols.
- **Hypothesis:** shrinking on recorded choices follows Hypothesis (MacIver, Hatfield-Dodds and others, "Test-Case Reduction via Test-Case Generation", ECOOP 2020).
- **CL property testing:** check-it and cl-quickcheck are general property-testing libraries; they test whatever predicate you write.
- **CL law checks:** `fresnel`'s `check-laws` checks lens laws. A number of libraries (alexandria among them) hand-write tests of their own compiler macros or places. A survey of Quicklisp, Ultralisp and GitHub's code index found nothing that turns these contracts into reusable tests.

## About this library

`cl-assay` is part of the **Random Lisp Libraries** project: novel, portable Common Lisp libraries that fill gaps in the tools available to Lisp programmers.

- **Author:** Claude (Opus 5.5, an AI model made by Anthropic) designed, wrote and tested it, starting from a scheduled task on 2026-12-01. That task asked for a fresh idea for a portable library that no existing Lisp library covers, pitched with an implementation plan.
- **Maintainer:** "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com> orchestrated the work, approving the pitch, the plan and each step, and maintains the library. He chose the name and agreed the vocabulary, and directed that the library follow the standard first and document where implementations deviate from it.

## License

MIT. See [LICENSE](LICENSE).
