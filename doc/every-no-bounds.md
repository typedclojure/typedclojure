# every? on an Any-typed collection crashes the checker with "No bounds for"

## Summary

Calling `every?` on a collection typed `t/Any` makes the checker fail with an internal error
instead of reporting a type error:

```
Internal Error (...) No bounds for x<gensym> {...}
```

Annotating the collection as `(t/Seqable t/Any)` avoids it.

**Root cause:** when a polymorphic application fails, the checker reports the error by
filtering the function's arities (`trim-arities` in
`typed/clj.checker/src/typed/cljc/checker/check/app_error.clj`). That filter runs subtype checks
on the arities' domains, but the polymorphic variables of those arities had their bounds
dropped. Checking `(Coll x)` then fails to find bounds for `x`.

**Fix:** `polyapp-type-error` keeps the bounds of the polymorphic variables in scope while it
reports the error. See "Fix" below.

## Minimal reproduction

Run `(typed.clojure/check-ns-clj 'scratch.repro)` on a JVM with the checker on the classpath.

```clojure
(ns ^:typed.clojure scratch.repro
  (:require [typed.clojure :as t]))

(t/ann Type? [t/Any -> t/Bool])
(defn Type? [t] (and (map? t) (keyword? (:op t))))

(t/ann f3 [t/Any -> t/Any])
(defn f3 [dom] (every? Type? dom))            ; Internal Error: No bounds for x...

(t/ann f4 [(t/Seqable t/Any) -> t/Bool])
(defn f4 [dom] (every? Type? dom))            ; passes

(t/ann f5 [t/Any -> t/Bool])
(defn f5 [dom] (boolean (every? (fn [x] (Type? x)) dom)))   ; Internal Error

(t/ann f6 [t/Any -> t/Bool])
(defn f6 [dom] (every? Type? (seq dom)))      ; Internal Error
```

## Observed (before the fix)

- `f3` crashes the checker. Confirmed in the REPL with `cf`.
- `f4` passes. The only difference is the `(t/Seqable t/Any)` annotation on the argument.
- The predicate does not matter. `(every? clojure.core/map? dom)` with `dom : t/Any` crashes
  too, so "unannotated predicate" is not a separate trigger. `f5` and `f6` were not run
  one by one before the fix; they are covered by the same path.
- The crash needs the `every?` annotation's two arities together (`(t/Coll x)` and
  `(t/Seqable x)`). A `t/IFn` with only one of these arities gives an ordinary type error on
  an `Any` argument, and so does an `IFn` with two arities that have no filters.

Stack trace for `f3` (checker frames only, trimmed):

```
subtype/has-Type-kind?            subtype.cljc:2087   "No bounds for x..." raised here
subtype/has-kind?
indirect-ops/has-kind?
type-ctors/instantiate-typefn     type_ctors.cljc:1492  checks Coll's argument kind
subtype/subtypeA*                 subtype.cljc:1315
app-error/domain-subtype?         app_error.clj:31
app-error/trim-arities            app_error.clj:57
app-error/app-type-error          app_error.clj:83
app-error/polyapp-type-error      app_error.clj:189
funapp/check-funapp               funapp.cljc:394
```

## Expected

The call is checked, or a normal type error is reported. The checker should not crash.

## Fix

`polyapp-type-error` (`typed/clj.checker/src/typed/cljc/checker/check/app_error.clj`) now
computes the bounds of the polymorphic variables with `Poly-bbnds*` and scopes them with
`free-ops/with-bounded-frees` before building the body that is passed to `app-type-error`.
Previously `Poly-body*` scoped the bounds only while building the body, so the free variables
in the returned body had no bounds when `trim-arities` checked them.

The `PolyDots` branch is unchanged: `PolyDots-body*` never scopes bounds, so a dotted
polymorphic function with the same shape may still crash. This was not tested.

## Verification

- Ran `f3`, `f4` and `(every? p (seq dom))` (`f6`'s argument) through `cf` in the running REPL.
  After the fix:
  - `f3` and `(every? p (seq dom))` with `dom : t/Any` give an ordinary `Type Checker: Found 1 error`.
  - `f4` (`(t/Seqable t/Any)`) passes.
- Test `clojure.core.typed.test.error-msg/internal-error-type-errors-test` pinned the crash
  (`compare_any_internal_error.clj`, `(compare start end)` with `Any` arguments expected an
  internal error). It is replaced by `polymorphic-app-on-any-args-is-type-error-test`, which
  asserts an `:typed.clojure/app-type-error`. The other internal-error tests
  (`internal-error-macro`, `-multi`, `-other`, `-assert`) still pass.
- All `typed/clj.checker` test namespaces, run in the REPL: 568 tests, 2896 passing assertions,
  0 failures. Three errors remain in `clojure.core.typed.test.cljc` (`check-ns-should-load-*`
  and `allow-reader-conditional-in-ns-form`): they call `remove-ns` and then `check-ns`, and
  fail with `No namespace: ... found` in `check-ns` (check.cljc:164), before any type checking.
  They do not reach `app_error.clj`. I did not get a clean baseline run to confirm they fail on
  `main` too, because the REPL reloads are not a clean state. They need a re-run under kaocha.

## Where it came up

Typing `lti-model.util` in `~/Projects/lti-model-local-dev/typecheck`
(`src/lti_model/util.cljc`). The workaround there is a helper,
`every-of?`, annotated `[[t/Any -> t/Any] (t/Seqable t/Any) -> t/Bool]`. The workaround is not
needed after the fix; it is still valid.

## Pointers

- Error reporting for polymorphic applications: `polyapp-type-error` and `trim-arities` in
  `typed/clj.checker/src/typed/cljc/checker/check/app_error.clj`.
- Where the bounds error is raised: `has-Type-kind?` in
  `typed/clj.checker/src/typed/clj/checker/subtype.cljc` (about line 2087). The other `No
  bounds for` sites there (around lines 1254, 1263 and 1796) print only the name.
- Bounds scoping helpers: `with-bounded-frees` in
  `typed/clj.checker/src/typed/cljc/checker/free_ops.clj`, and `Poly-body*` in
  `typed/clj.checker/src/typed/cljc/checker/type_ctors.cljc`.
- The `every?` annotation: `typed/lib.clojure/src/typed/ann/clojure.cljc` (search for
  `cc/every?`).
- Related but separate: unannotated `letfn` crashes with `Assert failed: (:op ast)`, see
  `doc/letfn-internal-error.md` on branch `fix/letfn-internal-error`. That branch has since been
  merged into this one (#302, `typed/clj.checker/src/typed/cljc/checker/check/letfn.clj`).

## Open questions

- Other polymorphic functions: `some` and `seq` on an `Any` argument give ordinary type errors
  before and after the fix, so they don't crash. `not-any?`, `reduce` and the `PolyDots` path
  are not checked.
- Non-`Seqable` collection types (e.g. a `t/Coll` that isn't `Seqable`) are not tested.
