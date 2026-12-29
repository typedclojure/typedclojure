# index-free-in? drops opts for Function domain/range

Bug: `index-free-in?` on a Function type checks its range with `index-free-in?`
but does not pass `opts` through, so the range check loses the options it needs.

Pointers (this worktree):
- typed/clj.checker/src/typed/cljc/checker/free_in.cljc:61 — the `st*` closure
  calls `(index-free-in? ... t opts)` for the :fixed/:rest/:drest/:prest/:pdot/:kws case.
- typed/clj.checker/src/typed/cljc/checker/free_in.cljc:75 — `index-free-in?` definition.
- typed/clj.checker/test/typed_test/cljc/checker/free_in.cljc:19 — `index-free-in-test`.

Origin: extracted from the scittle-checker-changes branch, where this one-line
fix and its test were mixed in with scittle work.
