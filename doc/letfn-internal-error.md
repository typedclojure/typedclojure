# Internal error on unannotated `letfn` instead of the delayed "letfn requires annotation" error

## Summary

Checking a namespace that contains an unannotated `letfn` crashes the checker with an
internal error, instead of reporting the documented delayed error:

```
Internal Error (...) while checking top-level form (defn a2 ...): Assert failed: (:op ast)
```

The checker is meant to report `letfn requires annotation, see: clojure.core.typed/letfn>`
(see `typed/clj.checker/src/typed/cljc/checker/check/letfn.clj`, `check-letfn`). The
`letfn>` form with per-binding annotations works, so this is a bug in the unannotated path.

## Minimal reproduction

```clojure
(ns ^:typed.clojure scratch.repro
  (:require [typed.clojure :as t]))

(t/ann a1 [t/Any -> t/Any])
(defn a1 [t]
  (letfn [(name-to [outer t] (or (name-to outer t) t))]
    (name-to 0 t)))

(t/ann a2 [t/Any -> t/Any])
(defn a2 [t]
  (letfn [(name-to [outer t] (name-to outer t))]
    t))
```

Check with `(typed.clojure/check-ns-clj 'scratch.repro)` on a JVM with the checker on the
classpath. Both `a1` and `a2` report `Internal Error ... Assert failed: (:op ast)`.
A `let` with a local `fn` in the same position does not crash.

The annotated form passes:

```clojure
(t/ann a3 [t/Any -> t/Any])
(defn a3 [t]
  (clojure.core.typed/letfn> [name-to :- [t/Any t/Any -> t/Any]
                              (name-to [outer t] (name-to outer t))]
    (name-to 0 t)))
```

## Why it matters

`lti-model/util` uses `letfn` in `abstract-by` and `instantiate-by`. Without the annotated
`letfn>` workaround, those namespaces crash the checker. With it, they still report
`No bounds for <gensym>` internal errors on local functions (in `subtype` helpers) and
many `Cannot invoke type: t/Any` errors. Those second-order errors are a separate issue
and are not covered here.

## Suspected location (not confirmed)

`check-letfn` runs `ana2/run-pre-passes` on each binding and `ana2/run-passes` on
`(-> body :statements 0)` before deciding whether annotations exist. On the unannotated
path the first statement is not the quoted annotation vector, so that AST is passed through
the pass pipeline anyway. The `(:op ast)` precondition probably fails in one of those passes
(`with-meta.clj` and `file_mapping.clj` both `case` on `(:op ast)`). Confirm with a stack
trace from the `Internal Error` before changing anything.

## Expected behaviour

The unannotated `letfn` should report the delayed error
`letfn requires annotation, see: clojure.core.typed/letfn>` and return an error type for
the form. Checking should continue normally for the rest of the namespace.

## Suggested tests

- Unannotated `letfn` in a `check-ns` test: expect the delayed "letfn requires annotation"
  error, not an internal error.
- Annotated `letfn>` in the same test: still passes (see `letfn>-test` in
  `typed/clj.checker/test/clojure/core/typed/test/core.cljc`).
