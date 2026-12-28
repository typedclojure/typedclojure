# every? on an Any-typed collection crashes the checker with "No bounds for"

## Summary

Calling `every?` on a collection typed `t/Any`, or with an unannotated predicate, makes the
checker fail with an internal error instead of checking the call:

```
Internal Error (...) No bounds for x<gensym> {...}
```

Annotating the collection as `(t/Seqable t/Any)` avoids it.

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

## Observed

- `f3`, `f5` and `f6` crash the checker.
- `f4` passes. The only difference is the `(t/Seqable t/Any)` annotation on the argument.

## Expected

The call is checked, or a normal type error is reported. The checker should not crash.

## Where it came up

Typing `lti-model.util` in `~/Projects/lti-model-local-dev/typecheck`
(`src/lti_model/util.cljc`). The workaround there is a helper,
`every-of?`, annotated `[[t/Any -> t/Any] (t/Seqable t/Any) -> t/Bool]`.

## Pointers for investigation

- Checker `every?` handling: search `typed/clj.checker/src` and `typed/clj.runtime/src` for
  `every?` and for `No bounds for`.
- Where `No bounds for` is raised: search `typed/clj.checker/src` for `No bounds`.
- Polymorphic instantiation of `every?`: `clojure.core` annotations in
  `typed/lib.clojure/src` (search for `every?`).
- Related but separate: unannotated `letfn` crashes with `Assert failed: (:op ast)`, see
  `doc/letfn-internal-error.md` on branch `fix/letfn-internal-error`.

## Open questions

- Is the crash only when the collection type is `Any`, or also when it is some other
  non-`Seqable` type?
- Does the same happen for other polymorphic predicates like `some`, `not-any?`, or `reduce`?
