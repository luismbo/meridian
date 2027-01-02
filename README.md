# meridian

[![test](https://github.com/luismbo/meridian/actions/workflows/test.yml/badge.svg?branch=master)](https://github.com/luismbo/meridian/actions/workflows/test.yml)

A testing framework for Common Lisp: failures name a file and a line,
test output is captured and shown only when something goes wrong, and
results are data before they are text — so JUnit XML, TAP and GitHub
annotations are all consumers of one result graph.

A meridian is a line, and naming the exact line is the point.

## Synopsis

```lisp
(defpackage #:my-lib/test
  (:use #:cl #:meridian))

(in-package #:my-lib/test)

(deftest parse-empty ()
  (is (null (parse ""))))

(deftest parse-nested (:tags (:slow))
  (format t "warming rule cache...~%")
  (let ((x (parse "(a (b c))")))
    (is (= 2 (length x)))
    (is (equal '(b c) (second x)))))
```

```
MY-LIB/TEST> (run "my-lib/test")
running 2 tests in 1 suite (seed 8419230576)

MY-LIB/TEST .F

---- MY-LIB/TEST::PARSE-NESTED stdout ----
warming rule cache...

---- MY-LIB/TEST::PARSE-NESTED ----
assertion failed at tests/parser.lisp:16:5:

    (EQUAL '(B C) (SECOND X))
  '(B C)     => (B C)
  (SECOND X) => (B . C)

test result: FAILED. 1 passed; 1 failed; 0 errored; 0 skipped; finished in 0.001s
3 checks in 2 tests · rerun with :seed 8419230576
```

`parse-empty` passed, so nothing it printed was shown. `parse-nested`
failed, so its output was surfaced, the line it was written on is named,
and each argument's value is reported.

## What it does differently

**Exact assertion lines.** A failure resolves to the line and column of the
`is` form itself, not the `deftest` around it. On SBCL the mechanism is
`(sb-c:source-location)` emitted *into* the macroexpansion — inside a macro's
body it would capture the macro's own definition site — giving a
subform-precise form number, which `sb-di:form-number-translations` walks back
to the exact subform. Resolution is lazy: a passing run never reads a source
file.

CCL has source notes, which usually say as much. ECL, ABCL and Miser only know
the toplevel form, and CLISP nothing, so there the check is looked for: the
toplevel form, or else the definition of the test, is read back and searched
for the form that the check recorded. SBCL and CCL do that too when they have
to, as after a `#.`. If the same check is there twice, or not at all because a
macro made it, you get the line of the toplevel form or of the test instead.
For a check in a function outside the test, CLISP, and ABCL when it loads
source, report the line of the test, or only the file if it is another.

**Output captured per test.** `*standard-output*`, `*error-output*` and
`*trace-output*` are bound per test and surfaced only on failure.
`*debug-io*`, `*query-io*` and `*terminal-io*` are deliberately left
alone, which is what keeps the interactive debugger usable while output
is captured.

**Results are an object graph.** `run-result` → `suite-result` →
`test-result` → `assertion-result`, all CLOS and all subclassable.
Reporters consume it incrementally while the run happens; exporters
consume the finished tree.

**Reports show what the check saw.** The values of a failed check are
printed when it fails, as is the message of an error, so changing an object
later does not change the report. Objects that are circular, or whose
`print-object` signals an error, do not break it either. Each value is cut
off after `*printed-length*` characters. `result-values` still has the
objects themselves, and `result-printed-values` the text.

**A suite is a package.** A `deftest` in `MY-LIB/TEST` belongs to suite
`MY-LIB/TEST`, with no `in-suite` bookkeeping. `MY-LIB/TEST/PARSER` is
selected as its child, so the package-inferred-system naming convention
doubles as the test hierarchy. Tags are orthogonal.

**Tests are not functions by default.** `(deftest foo ...)` does not
define `(defun foo ...)`, so a test cannot clash with the function it
tests. Pass `:function t`, or bind `*define-test-functions*`, to opt in.

**Reproducible ordering.** Tests are shuffled within each suite and the
suite order is shuffled too. The seed is a plain integer from a built-in
xorshift generator rather than a `*random-state*`, so it can be printed
in a CI log and replayed anywhere: `(run "my-lib/test" :seed 8419230576)`.

**Reproducible random numbers.** Each test gets its own `*random-state*`,
derived from the seed and the test's name, so the same seed makes `random`
return the same numbers again, whichever other tests run. That covers the
generators of `for-all` as well. It does not cover threads the test creates,
and the numbers differ between Lisps.

## Running

```lisp
(run)                                   ; everything
(run "my-lib/test")                     ; a suite and its children
(run 'parse-nested)                     ; one test
(run '(parse-empty parse-nested))       ; several
(run "my-lib/test" :exclude-tags '(:slow) :reporter :verbose)
```

| keyword | meaning |
| --- | --- |
| `:tags` / `:exclude-tags` | select by tag |
| `:seed` | replay an ordering |
| `:shuffle` | `nil` for definition order |
| `:reporter` | `:dots` (default), `:verbose`, `:quiet`, or an instance |
| `:capture` | `:on-failure` (default), `nil`, `t` |
| `:on-failure` | `:debug`, `:continue`, `:abort-test`, `:default` |
| `:jobs` | run this many tests at once (needs `meridian/parallel`) |

`:on-failure :default` enters the debugger when interactive and carries on
when not, so the same test suite suits both the REPL and CI. "Interactive"
means a terminal, or SLIME or SLY.

The debugger is entered for failed checks and for unhandled errors. Its
`abort-test` restart gives up on the test; `continue` carries on after a failed
check, and an error's own restarts resume the test as if nothing had happened.
Otherwise an error is recorded with its backtrace, of which the report shows
`*backtrace-length*` frames and `result-backtrace` has the rest.

## Exporting

```lisp
(let ((run (run "my-lib/test")))
  (export-results run :junit :to #p"results.xml")
  (export-results run :github))         ; to *standard-output*
```

`:junit` (Surefire dialect, with `classname` set to the suite and
`system-out`/`system-err` from the capture buffers), `:tap` (TAP 14),
`:github` (Actions annotations, which put failures on the PR diff),
`:sexp` (the tree, readable back with
`read` in any Lisp image, since names, forms and values are strings).

Adding a format is one `write-results` method on a finished tree; it
needs no change to the runner or the reporters.

## Fixtures

A fixture is one thing: a function wrapped around the rest of the run. That
covers setup, teardown and dynamic binding without three concepts, and it
composes — so a fixture list can be concatenated, computed, or inherited.

```lisp
(define-fixture temp-db ()
  (let ((*db* (make-temp-db)))
    (unwind-protect (call-next) (drop-db *db*))))

(define-fixture temp-dir (&key (prefix "meridian"))
  (let ((*dir* (make-temp-directory prefix)))
    (unwind-protect (call-next) (delete-directory *dir*))))

(deftest round-trips (:fixtures (temp-db (temp-dir :prefix "round")))
  (is (eql 42 (fetch *db* (store *db* 42)))))
```

The first spec is outermost; teardown unwinds in reverse. `unwind-protect`
around `(call-next)` is what makes teardown survive a failing test.
Arguments are evaluated when the test runs.

A fixture passes values to its test by binding a special variable. That is
the deliberate trade: 5am's macro-inlined fixtures can share *lexical*
bindings but cannot compose a list built at run time, and composition is what
the survey rates parachute and lisp-unit2 highest for.

Suites take fixtures too, and children inherit them outermost-first:

```lisp
(setf (suite-fixtures "MY-LIB/TEST") '(temp-db))
```

Those run around each test. For something to do once for a whole suite, there is
`suite-once-fixtures`, which child suites do not inherit:

```lisp
(setf (suite-once-fixtures "MY-LIB/TEST") '(database-server))
```

If such a fixture fails before the tests, each of them is `:errored`; if it fails
afterwards, that is a result of its own. With `:jobs`, tests run in other
threads, which do not see the variables it binds.

`with-fixtures` applies them outside a test, and `fixtures-for-suite` shows
what a given suite will get.

## Timeouts, rerunning, parallelism

```lisp
(deftest talks-to-the-network (:timeout 10)
  (is (fetch "http://localhost:8080")))
```

A test that overruns is `:timed-out`, which is a distinct status: it counts
separately in the summary and exports as a JUnit `<error>`. It is implemented
with a timer on SBCL, and with a thread that interrupts the test on CCL, ECL,
ABCL and Miser; CLISP warns once and ignores it. The clock stops while the
test, or a thread with its [context](#checks-in-other-threads), is in the
debugger, so you can take your time there. (On CCL it goes on during a `break`,
but a test does not time out while in one.)

Every run records its seed and its failures in `*state-file*`
(`.meridian-state` by default), so a failure in CI can be rerun locally from
the log alone:

```lisp
(run :failed)       ; whatever failed last, this image or a previous one
(run :all)          ; everything, explicitly
```

Loading `meridian/parallel` lets a suite's tests run at once:

```lisp
(run "my-lib/test" :jobs 4)
(run "my-lib/test" :jobs (meridian-parallel:default-jobs))
```

Tests within a suite run concurrently while suites stay sequential, which
keeps the per-suite progress line readable. Parallelism and per-test capture
are the same feature twice — once each test's output has its own buffer,
running them at once stops producing interleaved noise. A parallel run always
carries on past failures rather than entering the debugger, since a debugger
entry from a worker thread is unusable.

The system installs itself into two documented hooks, `*parallel-map*` and
`*report-lock-function*`, and changes nothing until `:jobs` exceeds 1. It
depends on [bordeaux-threads](https://github.com/sionescu/bordeaux-threads)
for its threads and locks; the core does not. It is tested on SBCL, CCL, ECL
and ABCL. There is no port of it to Miser yet, so no `:jobs` there either.

## Compatibility layers

Each is a separate system in its own package, built strictly on meridian's
public API — a layer that needs an internal symbol is a bug report against
that API, which is the point of having six of them.

| system | package | notes |
| --- | --- | --- |
| `meridian/rt` | `regression-test` (`rt`, `rtest`) | `deftest` `do-test` `do-tests` `get-test` `rem-test` `rem-all-tests` `continue-testing` `pending-tests`. Comparison is RT's own `equalp-with-case`, not `equalp`. |
| `meridian/fiasco` | `fiasco` | `define-test-package` `deftest` `is` `signals` `not-signals` `finishes` `skip-unless` `with-expected-failures` `run-package-tests` `run-failed-tests`. Fiasco's model is meridian's, so this layer is thin. |
| `meridian/stefil` | `stefil` | Adds `in-suite` / `in-root-suite` / `defsuite` (an explicit, non-package hierarchy) and `defixture` / `with-fixture` / `with-fixtures`. |
| `meridian/5am` | `fiveam` (`5am`) | `def-suite` `test` `def-test` `is-every` `def-fixture`, `run` `run!` `explain` `debug!` `!`, and property testing: `for-all` with `gen-integer` `gen-float` `gen-character` `gen-string` `gen-list` `gen-tree` `gen-buffer` `gen-one-element`. |
| `meridian/rove` | `rove` | `deftest` with `:marks` and `:timeout`, `testing` `failing` `ok` `ng` `signals` `outputs` `expands` `matches` `skip` `plan`, `setup` `teardown` `defhook` and the `each-` and `-around` hooks, `run` `run*` `run-suite` `run-test` `run-tests`. |
| `meridian/parachute` | `parachute` (`org.shirakumo.parachute`) | `define-test` with `:parent` `:depends-on` `:fix` `:skip` `:time-limit` `:serial`, `true` `false` `is` `isnt` `is-values` `isnt-values` `of-type` `fail` `fail-compile` `finish`, `group` `skip` `skip-on` `with-forced-status` `with-shuffling`, `define-fixture-capture` and `-restore`, `test` `test-toplevel`. |

An explicit suite hierarchy becomes a slash-separated suite name, so stefil's
`(defsuite (inner :in outer))` yields suite `OUTER/INNER` and selecting
`OUTER` picks up its children — the same matching the package hierarchy uses.

Known gaps, by layer: in 5am, no deferred compilation
(`*default-test-compilation-time*` is accepted and ignored). A circular
`:depends-on` is an error in one of the tests rather than in `run`, and `:jobs`
has no effect on suites with dependencies. `5am:run` returns a meridian
`run-result` rather than a list of 5am result objects; `results-status`,
`explain` and `!` all accept it. Stefil's `defsuite` body and
`with-captured-lexical-environment` are not implemented.

In fiasco and stefil, a test called from another test is a
[subtest](#subtests) of it, named after the test and its arguments.

In Rove, `testing` and `failing` blocks are subtests. As in the original, an
error in `ok` or `ng` is a failed check, and the test goes on after it and after
`skip`. Unlike there, the tests are shuffled. `run` returns whether everything
passed, and a meridian `run-result`. An error in a package's hooks fails its tests instead of ending the run. There
are no system hooks, `matches` does not rewrite snapshots, checks in `setup` and
the other hooks around a whole package are errors, and `run` lacks `:bail`,
`:list`, `:rerun`, `:failed-file`, `:durations`, `:shard` and the `:jsonl` style.

In Parachute, a test with a `:parent` is a subtest of it, as is a `group`. Named
alone, or needed by another test's `:depends-on`, it runs by itself. Dependencies
run first, even when they are not selected or the order is shuffled, and tests
that they rule out are skipped. Unlike in the original, a failed dependency then
fails the run even if it was not asked for. Since fixtures here restore global
variables and functions, `:jobs` has no effect on these tests. `test` takes the
reports `plain`, `summary`, `largescale`, `quiet` and `interactive`, and returns
a meridian `run-result`, which `status`, `results`, `results-with-status` and
`tests-with-status` accept. The classes of results and `eval-in-context` do not
exist, so neither do reports, checks or `:test-class`es of one's own;
`interactive` offers meridian's restarts; and `*abort-on-timeout-p*` does nothing
on CLISP.

A package-inferred system finds the Rove or Parachute layer only if ASDF knows
that it provides the package, so put the one you need in the `.asd` file, before
the `defsystem`:

```lisp
(register-system-packages "meridian/rove" '(:rove))
(register-system-packages "meridian/parachute" '(:parachute))
```

## Subtests

`subtest` gives a part of a test a result of its own, which is most useful in a
loop: an error, or `skip`, ends only the subtest, so the rest still runs.

```lisp
(deftest round-trips ()
  (with-open-database (db)
    (dolist (row (rows db))
      (subtest ("row ~a" (id row))
        (is (equal row (decode (encode row))))))))
```

The label is a string, a literal format string with arguments, or any other
form, whose value is printed. Subtests nest, and return the values of their
body. When one fails, so does its test, and the report says which it was:

```
---- MY-LIB/TEST::ROUND-TRIPS / row 17 ----
```

`(run '(round-trips "row 17"))` runs the test, but of its subtests only that
one. The rest of the test still runs, since the subtest may need it.

Subtests share the test's fixtures, timeout and captured output, and count as
one test in the summary. In JUnit they are test cases of their own, and in TAP
subtests.

## Assertions

`is`, `is-not`, `is-true`, `is-false`, `is-values`, `signals`,
`not-signals`, `finishes`, `pass`, `fail`, `skip`.

Checks that fail inside `with-expected-failures` do not fail the test. If none
fails, the test is an `:unexpected-pass`, which does fail the run: whatever was
broken seems to be fixed. The compatibility layers do not go that far, as the
frameworks they stand for do not.

`is` instruments the asserted form: for `(f a b)` where `f` is a
function, each argument is evaluated into a variable so a failure can
report what it actually was. Macros and special operators are left alone.

## Checks in other threads

Dynamic bindings do not cross thread creation, so a new thread does not know
which test it is working for. `*test-context*` is the one variable that says,
and `test-lambda` is a `lambda` that remembers it:

```lisp
(deftest squares-in-parallel ()
  (let ((thread (bt:make-thread (test-lambda () (is (= 4 (square 2)))))))
    (bt:join-thread thread)))

(lparallel:pmap 'list (test-lambda (x) (is (plusp (square x)))) '(1 2 3))
```

When you do not control the function, bind `*test-context*` through whatever
the thread API offers for initial bindings. For bordeaux-threads:

```lisp
(let ((bt:*default-special-bindings*
        (acons 'meridian:*test-context* meridian:*test-context*
               bt:*default-special-bindings*)))
  (code-that-spawns-threads))
```

- Pass the variable's *value*, as above. These alists hold forms, and a form
  naming the variable may be evaluated in the new thread, where it is `nil`.
  The value is an opaque object that evaluates to itself.
- `bordeaux-threads` and `bordeaux-threads-2` each have their own
  `*default-special-bindings*`. Neither affects threads made directly with an
  implementation's API, nor a pool's existing threads, nor (unless you bind it
  there too) threads started by the new threads.
- The context carries `with-expected-failures`. It does not carry captured
  output; pass `*standard-output*` on yourself if you need it, but only one
  thread should write to it at a time.
- Outside the test's own thread a failed check never enters the debugger or
  aborts the test, whatever `:on-failure` says, and `skip` has no test to skip.

Without the context, a check goes to the running test if there is only one,
which is always so without `:jobs`. If there are several, the check signals an
`unattributed-check` error, whether it passed or not. So does a check made
after its test has finished: join threads before the test returns. Either way
it is recorded first, in an `UNATTRIBUTED-CHECKS` result that fails the run, in
case something handles the error. Once the run is over, a late failure is a
warning.

### Errors in other threads

An error that a spawned thread does not handle makes its test `:errored`, with
the thread's backtrace, whether or not anyone joins the thread. The test is
found as for a check, or else the error becomes an `UNATTRIBUTED-ERROR` result.
Only that thread is ended, so the run survives even under SBCL's
`--non-interactive` or CCL's `--batch`. A test waiting for something the dead
thread should have done will still wait; give it a `:timeout`.

With `:on-failure :debug` the error is recorded and then goes to the debugger.
In an interactive session, so does any error in a thread without a context, but
unrecorded, since the thread may have nothing to do with the tests.

This works by replacing the global debugger hook during a run:
`*invoke-debugger-hook*` on SBCL, ECL, ABCL and Miser, and `*debugger-hook*`
elsewhere, except on CCL, which has a method on `ccl:application-error`
instead. The previous hook is called for everything else, and restored.

## Success that means nothing

A failed check stays failed: a later `skip` does not excuse it, and neither
does making it [in a thread the test spawned](#checks-in-other-threads).

The report warns about tests that passed without checking anything and about
runs that selected no tests; `run-or-error` treats the latter as an error,
except for `:failed`. `deftest` rejects options it does not know, and loading
a second test of the same name warns, though reloading a file does not.

## Status

Feature-complete against the original plan: core, source locations, output
capture, exporters, all six compatibility layers, composable fixtures,
timeouts, rerun-failed and parallel execution. `(asdf:test-system "meridian")`
runs 183 tests over 585 checks on SBCL in about six seconds, with a clean
compile and no dependencies in the core.

Writing the compatibility layers added twelve things to the public API, which
was the reason to write them: `*suite*` (explicit hierarchies), `register-test`
(the low-level definition entry point), `with-expected-failures` and the
`:expected-failure` status, `suite-once-fixtures`, `with-form-values` (what
`is` knows about a form, without the check), `call-recording-errors`,
`ensure-test` and `find-result` (for tests that need others to have run),
`call-with-timeout`, `:part-of` in `register-test` (for tests that others run
as subtests), and the reporter toolkit — `print-report`,
`print-failure-detail`, `print-value-table` and friends — that any custom
reporter needs.

The suite passes on SBCL, CCL, ECL, ABCL, Miser and CLISP, and CI runs all six;
CLISP skips the tests that need threads or timeouts, and Miser those that need
bordeaux-threads.

Known limits: `:timeout` and `:jobs` need threads, so neither works on CLISP;
backtraces on ECL only show natively compiled functions if they were compiled
with `(debug 3)`; CLISP calls any terminal interactive, so pass it
`:on-failure :continue` in CI; and output from threads a test
spawns *itself* escapes capture (its checks need not, see
[above](#checks-in-other-threads)), because dynamic bindings do not cross
`make-thread` — the same reason the parallel runner has to hand each worker
the run's context explicitly.

## Licence

MIT. See [LICENSE](LICENSE).
