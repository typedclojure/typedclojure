# typed.cljc.checker.remove: polymorphic bounds may not be bound

Status: not yet reproduced.

## Description

`remove*` (typed/clj.checker/src/typed/cljc/checker/remove.clj) handles a `Poly` type in its
`(r/Poly? old)` branch:

    (r/Poly? old) (let [vs (c/Poly-fresh-symbols* old)
                        b (c/Poly-body* vs old opts)]
                    (c/Poly* vs
                             (c/Poly-bbnds* vs old opts)
                             (remove* b rem opts)
                             opts))

`Poly-body*` and `Poly-bbnds*` are called with the plain `opts`. `Poly-body*` only scopes the
bounds of the fresh names inside its own instantiation. The recursive call `(remove* b rem opts)`
receives a body whose type variables are free names, with no bounds in `opts`. A bound lookup
inside that recursion can then fail with an internal "No bounds for x" error from subtype.

Commit ca628a7e6 ("Fix internal error when reporting polymorphic app type errors", #303) fixed the
same pattern in check/app_error.clj (`polyapp-type-error`) and check/utils.cljc
(`extend-method-expected`). Those call sites bind the names and bounds with
`free-ops/with-bounded-frees` before calling `Poly-body*`. `remove*` does not do this.

`remove*` has no `PolyDots` case, so only the `Poly` branch is in question.

## Pointers (main at tc/main 69d2e131a)

- remove.clj: `remove*`, `(r/Poly? old)` branch (lines 17-35). The recursive call is at line 34.
- type_ctors.cljc: `Poly-bbnds*` (line 1372) and `Poly-body*` (line 1381). `Poly-body*` binds the
  bounds with `free-ops/with-bounded-frees` only for its own instantiation.
- free_ops.clj: `with-bounded-frees` (line 90).
- subtype.cljc: the internal errors come from `(err/int-error (str "No bounds for " ...))`. On this
  branch they are at lines 1254, 1263, 1796 and 2087 (`subtype.cljc`, in the `subtype-` functions
  that look up a free's bounds).
- check/app_error.clj `polyapp-type-error` and check/utils.cljc `extend-method-expected`: the
  reference fix in ca628a7e6.

## Next steps for whoever picks this up

1. Reproduce: find a `Poly` type with a bound whose body hits `remove*` recursion with a free name,
   then call `remove*` with the bounds missing from `opts`.
2. If confirmed, bind the names and bounds with `free-ops/with-bounded-frees` around the
   recursive call, as in ca628a7e6.
3. Add a changelog bullet to `next-release-changes.md` only once fixed.
