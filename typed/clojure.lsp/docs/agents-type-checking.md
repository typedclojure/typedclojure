# Type checking namespaces with the typed.clojure LSP (notes for agents)

Read this before type checking a namespace in this repo, or before trusting an
LSP result. Several things look like they work and silently don't.

## How the pieces fit

- `.typedclojure-lsp/start` runs the `:typedclojure-lsp` bb task. That task
  starts (or connects to) a **long-lived nREPL** in the repo root and evaluates
  `(typed.clojure.lsp/start! in out)` inside it. The LSP server is the code
  loaded in that JVM, not the code on disk.
- The nREPL port is in `.nrepl-port` at the repo root.
- Each file check runs `typed.clojure.lsp.runner/check-file`, which calls
  `typed.clj.checker/check-ns-info` on the namespace declared in the file.

## Rules

1. **Typed Clojure does not reload code.** Edits on disk are invisible to a
   running nREPL until the namespace is reloaded. After editing `src/` or
   `test/` files used by the LSP, reload them:
   ```sh
   python3 typed/clojure.lsp/script/nrepl_eval.py \
     "(require 'typed.clojure.lsp.runner 'typed.clojure.lsp.protocol 'typed.clojure.lsp.server 'typed.clojure.lsp :reload) :reloaded"
   ```
   Run the command from anywhere in the repo. The script finds `.nrepl-port`.

2. **`t/ann` forms are registered only when typed analyzes the namespace that
   contains them.** An annotation in namespace `A` is visible to a check of
   namespace `B` only if `A` has been loaded with its `t/ann` forms evaluated
   in the running JVM. If a check of `B` reports `Unannotated var A/f`:
   - reload `A` in the nREPL (rule 1), or
   - evaluate the annotation in `A`'s namespace in the nREPL, e.g.
     `(in-ns 'typed.clojure.lsp.protocol) (clojure.core.typed/ann read-message ...)`.
   Do not add `t/ann` forms for `A`'s vars to `B`'s file as a workaround. It
   hides the problem, and it is how this was first handled, which was wrong.

3. **The LSP reports 0 diagnostics when the checker throws.** The server only
   writes `type checker threw: ...` to stderr and publishes nothing. A `0` from
   the LSP is not a pass. Confirm with a direct check (below), which reports
   `:result :exception` explicitly.

4. **Check a file directly** from `typed/clojure.lsp/` (the `:test` alias puts
   the checker on the classpath):
   ```sh
   cd typed/clojure.lsp && clojure -M:test -e "(require 'typed.clojure.lsp.runner) (let [r (typed.clojure.lsp.runner/check-file \"src/typed/clojure/lsp/server.clj\")] (println \"RESULT\" (:result r)) (when-let [e (:exception r)] (println \"EXC\" (ex-message e))) (doseq [x (:type-errors r)] (println \"ERR\" (get-in x [:env :line]) (get-in x [:env :column]) (:message x))))"
   ```
   `:result` is `:ok`, `:type-errors`, or `:exception`. Only `:ok` is a pass.

5. **Check through the LSP as an editor would, after a reload** (rule 1). Start
   the server with `.typedclojure-lsp/start`, send `initialize`, then
   `textDocument/didOpen` for the file, and read `textDocument/publishDiagnostics`.
   The LSP and the direct check should agree. If they don't, the nREPL is
   stale, or the check threw (rule 3). Reload, then compare again.

## The LSP checks the file as loaded, not as on disk

The LSP checks one top-level form at a time, from the editor's buffer. The form
is not evaluated (`:check-form-eval :never`), so a `defn` that is not yet in the
running JVM has no var. The checker then reports `Could not find var f in
namespace ns`, and the LSP publishes nothing for that form.

- **Load the file before you expect edit checks to work.** The runner requires
  the form's namespace if it is not loaded, but that loads the file from the
  classpath as it is on disk, not the buffer. A new `def` in an unsaved buffer
  needs the file loaded (e.g. `(load-file ...)` or a reload in the nREPL) first.
- **A namespace that is not on the classpath cannot be checked by edit.** The
  require fails, and the server logs `type checker threw`.
- **Edit checks are for the form you touched.** Other forms keep their last
  result until a save checks the whole namespace.

## Writing annotations that survive

- **Qualify Java classes in annotations** (`java.io.Reader`, not `Reader`).
  Unqualified names resolve in the checked namespace, not the one that
  declares the annotation, so cross-namespace annotations can break.
- **`t/tc-ignore` expands to `(do ...)` and types as `t/Any`.** A function whose
  body is wrapped in `tc-ignore` must declare `t/Any` as its return type, or
  you get a "Type mismatch: Expected X, Actual t/Any" error at the body.
- **Map destructuring in a parameter list** (`[{:keys [a b]} x]`) produces
  unannotated `clojure.core/to-array` errors. Destructure inside a `let`
  instead, or inside `tc-ignore`.
- **`(atom [])` infers `(Atom (HVec []))`**, and `conj` on it fails. Use
  `(atom (t/ann-form [] (t/Vec t/Any)))`.
- **`apply`, `str` over host methods, and JSON map access** often fail without
  annotations. Wrap those forms in `t/tc-ignore`.
- **`typed.clojure/check-ns-clj` is a thin wrapper.** The runner calls
  `((requiring-resolve 'typed.clj.checker/check-ns-info) nsym)` directly. The
  `typed.clojure` alias does not export `check-ns-info`.
- **`clojure.core/read` with options does not match typed's annotation**
  (it expects `(Reader, Bool)`). Wrap that call in `tc-ignore`.
- `Local became bottom when checking case` warnings are not errors.

## Known checker failures

- **`Assert failed: TODO typed.cljc.checker.type_rep.TCError ... (some-fn r/KwArgsSeq? r/CountRange?)`**
  is an internal typed error, not a type error. It stops the whole namespace
  check, so you get `:result :exception` and no type errors. It appeared in
  `typed-test.clojure.lsp.server-test`. It was not reduced to one form, and
  the bisect was interrupted. To reduce it, make copies of the file with one
  `deftest` each, in the same directory, with the namespace name changed to
  match the file name, and run the direct check on each copy. Delete the copies
  afterwards.
- **`No namespace: <ns> found`** when checking a copy means the copy's
  namespace name does not match its path under the source root.
- **Symptoms that did not change after an edit** usually mean the nREPL is
  stale (rule 1) or the annotation is not visible (rule 2). Reload first, then
  re-check, before changing the code.

## Recommended loop

1. Edit the file on disk. Re-read it before editing again: the file may have
   changed.
2. Reload the namespaces you changed in the nREPL.
3. Run the direct check. If it is `:exception`, the LSP's 0 means nothing.
4. Fix errors. Prefer an annotation. Use `tc-ignore` only where the form is
   untyped or typed reports an internal error, and say so in your summary.
5. Re-run the direct check and the LSP check. Both must agree before you report
   a file as clean.
6. Run the file's tests, since `tc-ignore` changes nothing at runtime but
   restructured code can break:
   `cd typed/clojure.lsp && clojure -M:test -e "(require 'typed-test.clojure.lsp.server-test 'typed-test.clojure.lsp.protocol-test) (clojure.test/run-tests 'typed-test.clojure.lsp.server-test 'typed-test.clojure.lsp.protocol-test)"`
