# Parking and resuming virtual threads: notes for this worktree

Branch `parking-vthreads`, created from `da08c3b0a` ("module testing fns") on `parallel-tests`,
the last commit that still had the yield runtime. The parallel module loader (`ns_loader.clj`)
and the later `user.clj` changes are not here; parallel loading is deferred.

## What the proof of concept has

- `typed/clj.runtime/src/typed/clj/runtime/yield.cljc`: a `make-instance` that returns a map of
  closures over per-instance state. The global instance backs the public vars.
  - `yield-point` expands to nil unless the system property `typed.cljc.checker.utils.trace` is "true".
  - Deadlines live in the `opts` map (`::yield/deadline`, `::yield/timeout-ms`). No dynamic vars.
  - Timed-out virtual threads park on a latch instead of being killed. `resume-parked!` releases
    them, and `destroy-parked!` ends the rest (called in a `finally`).
  - A registry keyed by UUID (`::yield/thread-id`) records each thread's state (`:running`/`:parked`),
    its label, and a mailbox. `send!` and `receive` pass messages, and a `:timeout-ms` message
    sets the next deadline after unpark.
  - Labels: on JDK 25+ a `ScopedValue` (`yield/scoped.clj`) carries the test name. On older JDKs
    labels come from a `StackWalker` fallback, and the scoped-value tests are skipped.
- `typed/clj.runtime/src/typed/clj/runtime/yield/scoped.clj`: the only file that names `ScopedValue`.
- Checker call sites: `check.cljc`, `subtype.cljc`, `check_form.cljc`, `clj/checker.clj`. Timeout
  exceptions are rethrown before the checker's catch-all wraps them as internal errors.
- `dev/src/typed/dev/parallel_test.clj`: the parallel runner (`run-tests-parallel`,
  `resume-parked!`, `destroy-parked!`, `with-parked`).
- `typed/clj.runtime/test/typed_test/clj/runtime/yield.clj`: unit tests for the runtime (25 tests in
  the earlier session, all passing then; not re-run in this worktree).

## Preferences the user has expressed

- Parking, not killing: a timed-out thread parks and can be resumed or destroyed later.
- No dynamic vars for per-thread state. `ThreadLocal` and `InheritableThreadLocal` are out for
  pooled threads. `ScopedValue` is accepted, and the JDK 25+ requirement is acceptable if the feature
  is omitted on older JDKs. `*report-counters*` is the one dynamic var that was fine.
- Deadlines and state go in `opts`, populated early (top-level forms), and not threaded through
  everything that already exists. Only code that takes `opts` cooperates.
- The yield point is a macro that compiles to nil unless the trace property is set.
- Timeout exceptions must be rethrown through every catch-all.
- Registry state is lock-based, and a thread that contends for it should park, not spin.
- Tests follow the `typed-test.*` idiom. Tests must not hang: guard every wait with a timeout, and
  avoid tests that call a blocking operation on a thread they then park.
- Interrupts must be respected: a caller's interrupt should unwind child threads and release
  any locks or permits they hold.
- Keep changes mergeable: flags default off, no behavior change when off.
- Don't commit unless asked. Use the scratchpad only if it still exists.
- Changelog: notable checker changes go in `next-release-changes.md`.

## Known problems

- Parallel module loading hung on `clj.checker`. The cause was not found. Virtual threads are
  not visible in thread dumps by default, and the leading hypothesis is pinning: a thread blocked
  on a semaphore inside a `synchronized` frame holds its carrier thread, and the machine has 4
  carriers. This is not relevant to parking, but it touches the same code.
- Clojure's `ns` macro marks a namespace loaded before its body runs. A concurrent `require` of that
  namespace then skips the load, so the loader must wait on in-flight files. This is why the
  loader needed a `require` wrapper.
- Parallel loading `clj.checker` and `typed.clojure` needed a sequential bootstrap of `typed.clojure`
  first, because some global state is installed during load and nothing requires it explicitly.
- Labels on JDK < 25 come from the stack walker only, and scoped-value tests are silent no-ops there.
- The full `test-clj-checker` run has not been tested under parallel running.

## Stepper: the demo we want

The parallel runner (`parallel_test.clj`) is a sketch of how vthreads should be treated in general.
The demo for the yield infrastructure is a stepper, not a parallel runner.

- One step is one yield point in `check-expr`. At each step the overseer can see the expected
  type, the type env (`::vs/lexical-env`) and the current form.
- The overseer drives a type check on a virtual thread. It resumes the thread for one step, the
  thread parks at its next step point, and the overseer inspects the state. The user can resume
  again, or stop.
- The registry is the channel both ways. The thread writes a snapshot into its own entry, and the
  overseer reads it with `thread-states`. The overseer sends the step command with `send!`.
- When the user is satisfied, they destroy the threads that are still parked. Nothing is killed
  while it is running.
- The test namespace is `typed-test.clj.checker.stepper`. It is tagged `:typed/serial`, and the
  parallel runner skips such tests in `user.clj`, because they enable yield points globally.

How it is built:

- `yield-point` takes an optional snapshot thunk. It is called only while the switch is on, and
  its result is written to the thread's registry entry as `:snapshot`, with a `:yields` counter.
  `check-expr` passes `{:form :expected :lexical-env}`.
- A step is a message `{:timeout-ms 0 :at-snapshot true}`, then `resume!`. `:at-snapshot`
  limits that park to yields that pass a snapshot. Other yield points, such as the one in
  `subtype.cljc`, do not park a stepped thread. Without this the overseer would wait on a park
  that never advances the yield count.
- `resume!` now installs a fresh latch. Before, a resumed thread could never park again, because
  the one latch stayed at zero. `park!` captures the latch before it advertises the park.

Known limits:

- `resume!` wakes every parked thread, because there is one latch per instance. Two steppers
  running at once would step each other. Per-thread resume needs a latch per thread, or a park
  that waits on the mailbox.
- The step count is the number of `check-expr` entries, which includes sub-forms and re-checks
  after macroexpansion (for example `(let [x 1] ...)` shows a `let*` step too).

## Suggested next steps

1. Re-run `typed-test.clj.runtime.yield` in this worktree to confirm the baseline. (Done: 25 tests,
   64 assertions pass after the stepper changes.)
2. Park and resume a real checker test: a `check-form-info` on a slow form, parked at its yield
   point, then resumed, with the result compared to a sequential run. (The stepper tests do this
   on a small form.)
3. Check the registry while threads are parked (`thread-states`), then `destroy-parked!` clears it.
4. Decide whether mailboxes are needed for the first use case, or whether park/resume is enough.
   (The stepper uses mailboxes for its step command.)
5. Per-thread resume, so that more than one stepper can run at once.
