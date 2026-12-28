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

## Cause

`check-letfn` (`typed/clj.checker/src/typed/cljc/checker/check/letfn.clj`) looks for the
annotation vector in the first statement of the body:

```clojure
(update-in body [:statements 0] ana2/run-passes opts)
```

When the letfn body has no statements (for example `(letfn [...] t)`, where the body is a
single expression), `[:statements 0]` is `nil`. `run-passes` then walks `nil`, and the
`(:op ast)` precondition in `eval-top-level` fails. The captured stack goes
`check-letfn` -> `update-in` -> `run-passes` -> `eval-top-level`.

The unannotated path never needed the pass at all, so the fix only runs it when there is a
first statement.

## Fix

Only run the passes on `(:statements body)` when it is non-empty. The existing checks then
see no quoted annotation and report the delayed `letfn requires annotation` error.

## Tests

`unannotated-letfn-test` in `typed/clj.checker/test/clojure/core/typed/test/core.cljc`
covers an unannotated `letfn` with a bare body and one with a statement before the body.
It fails on the old code with the internal error and passes with the fix.

## Expected behaviour

The unannotated `letfn` should report the delayed error
`letfn requires annotation, see: clojure.core.typed/letfn>` and return an error type for
the form. Checking should continue normally for the rest of the namespace.

## Tests

- Unannotated `letfn` (`unannotated-letfn-test`): the delayed "letfn requires annotation"
  error, not an internal error.
- Annotated `letfn>` (`letfn>-test`): still passes.
