# Proposal: element type parameter for `clojure.lang.PersistentQueue`

## Problem

`clojure.lang.PersistentQueue` has no annotation in `typed/lib.clojure`, so the checker
treats it as an opaque class. `peek`, `pop`, `conj` and `seq` on it give `t/Any`, and an
element type cannot be tracked. In `lti-model.repl.keys` this forces the
`pending` atom to be annotated `(t/Atom1 t/Any)`, and every byte read from it is `Any`.

Clojure's `PersistentQueue` implements `IPersistentList`, which extends
`IPersistentStack`. So `t/Stack` already describes its `peek` and `pop`, but the
element type is lost because `IPersistentStack` is only covariant in `a`, and the
queue is not registered with a type argument.

## Proposal

1. **Register the class with one covariant type parameter**, mirroring `PersistentVector`
   in `typed/lib.clojure/src/typed/ann/clojure/base.cljc`:

   ```clojure
   clojure.lang.PersistentQueue
   {:args #{1}
    :pred (fn [this a?]
            `(every? ~a? ~this))}
   ```

   and an alias `t/PersistentQueue` for `(t/TFn [[x :variance :covariant]] clojure.lang.PersistentQueue ...)`,
   so that users can write `(t/PersistentQueue Byte)`.

2. **Annotate the operations** that the queue shares with other stacks, so the element type flows
   through them:

   ```clojure
   cc/peek  (t/All [x] (t/IFn [(t/I t/NonEmptyCount (t/PersistentQueue x)) :-> x]
                              [(t/PersistentQueue x) :-> (t/Nilable x)]))
   cc/pop   (t/All [x] [(t/PersistentQueue x) :-> (t/PersistentQueue x)])
   cc/conj  -- via existing IPersistentCollection, element type joins with the queue's type
   ```

   `peek` and `pop` on a plain `t/Stack` keep their existing overloads, so vectors and lists are
   unaffected.

3. **Empty queue constant.** `clojure.lang.PersistentQueue/EMPTY` is annotated
   `(t/PersistentQueue t/Nothing)`, so `(atom PersistentQueue/EMPTY)` can be widened to
   `(t/Atom1 (t/PersistentQueue Byte))` by annotation.

## Expected effect on `lti-model.repl.keys`

With `(t/ann pending (t/Atom1 (t/PersistentQueue Tok)))` the `peek`/`pop` calls in `take-raw`
and `poll-ms` check with element type `Tok`, and `ann-form` casts are not needed.

## Tests to add

- `(peek (PersistentQueue/EMPTY-as (t/PersistentQueue Long)))` has type `Long` (nilable on the
  unguarded overload).
- `pop` keeps the element type.
- `(t/Stack ...)` behaviour for vectors and lists is unchanged (existing tests).

## Open questions

- Whether `conj` should widen the element type or be checked against it.
- Whether `PersistentQueue` should be a `t/Stack` alias for a non-generic use.
