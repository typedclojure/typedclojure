# Enhancement: element type parameter for PersistentQueue

Kind: enhancement, not a bug. Nobody investigates this on the branch yet.

## Request

Add a type parameter to `clojure.lang.PersistentQueue` in the checker, so element types
survive `peek`, `pop` and `seq`.

Motivating case: `lti-model.repl.keys/pending` in
`~/Projects/lti-model-local-dev/typecheck/src/lti_model/repl/keys.clj` is an atom of a
`PersistentQueue`. It is annotated `(t/Atom1 t/Any)` because the checker does not model the
queue, so every byte read from it is `Any`.

Design: `design/persistent-queue-type-param.md` (commit 3282b56).

## Pointers

Found by searching this repo.

- `typed/lib.clojure/src/typed/ann/clojure/base.cljc`
  - `IPersistentStack` (line ~208): covariant in `a`. `PersistentQueue` implements
    `IPersistentList`, which extends `IPersistentStack`.
  - `clojure.lang.PersistentVector` (line ~688): the pattern for a class with one type
    argument (`:args #{1}` with a `:pred`).
  - No annotation mentions `PersistentQueue` in `typed/`, `lsp/` or the worktrees.
- `typed/lib.clojure/src/typed/ann/clojure.cljc`
  - `t/Stack` alias (line ~852): `clojure.lang.IPersistentStack`, covariant.
  - `cc/peek` (line ~2432): overloads for `(t/I t/NonEmptyCount (t/Stack x))` and `(t/Stack x)`.
  - `cc/pop` (line ~2435): overloads for `t/List`, `t/Vec`, `t/Stack`.

Downstream user: `lti-model.repl.keys` (`pending`, `take-raw`, `poll-ms`), which uses
`pop`/`peek` on `pending`. Its test `test/lti_model/repl/keys_test.clj` resets `pending` to
`PersistentQueue/EMPTY` and calls `swap! ... conj`.

## Not in this branch

No code, tests or reproduction have been done here.
