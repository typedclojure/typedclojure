# Working with the running Clojure system

A Clojure nREPL is usually already running for this project, on the port in `.nrepl-port` at the repo root. Use it. Sometimes only a submodule's REPL is running, so there is no `.nrepl-port` at the root. To find the running REPLs, search for the file recursively: `find . -name .nrepl-port -not -path '*/node_modules/*'`. Use the one for the code you are working on, which is the nearest one above it or in its own directory. Do not start a new `clojure`/`clj`/`lein` JVM to evaluate code or run tests: starting one is slow.

Evaluate code in the running system with:

```
bb repl --connect "localhost:$(cat .nrepl-port)" -e '(...)'
```

For longer code, put it in a file in the scratchpad and pass `-e "$(cat file.clj)"`.

## Picking up changes in the running REPL

Pick the lightest step that works, and move to the next only if it fails:

1. **One changed function:** re-evaluate that `defn` in its namespace in the REPL, so the var is refreshed. Then re-run the tests.
2. **Several changed functions, or step 1 didn't work:** `(require 'ns.name :reload)`.
3. **Reload can never work** (for example a `defonce`, or a `defprotocol`, `defmulti` or record whose definition must not be re-evaluated), go straight to step 4.
4. **Remove and re-create the namespace:** `remove-ns`, then `disj` the namespace from `@#'clojure.core/*loaded-libs*`, then `require` it.

Whichever step you use, do the same for every namespace that depends on the changed one, so they pick up the new vars. Otherwise two versions of the same namespace exist, and the dependents keep the old vars. Reload dependents in dependency order, or re-require them after `remove-ns`.

Check the cause before changing state: is the namespace in the REPL (`find-ns`), and is it still in `*loaded-libs*`? Run the failing tests alone, to see whether the failure depends on earlier runs.

**Stabilize REPL state without restarting.** If the REPL gives odd results, such as errors in unrelated tests or missing namespaces, clear every Typed Clojure namespace and load the namespaces you need again:

```
(doseq [n (filter #(re-find #"^(typed|typed-test|clojure\.core\.typed)\." (str (ns-name %))) (all-ns))]
  (remove-ns (ns-name n)))
(dosync (alter @#'clojure.core/*loaded-libs* (fn [libs] (into #{} (remove #(re-find #"^(typed|typed-test|clojure\.core\.typed)\." (str %)) libs)))))
```

Then `require` the namespaces under test. Do not restart the REPL to fix state.

**Restart the REPL** only when a Maven or git dependency changes, or when you add a new submodule that must be on the classpath, since those are not on the classpath until the REPL starts. Restarts are slow. To restart, call `./script/restart-repls`, then wait for `.nrepl-port` to reappear, polling for no more than 30 seconds.

## Tracing

The trace macros (`trace-event` and the older `trace`, `trace-when` and `trace-when-let`, in `typed.cljc.checker.utils`) read the system property `typed.cljc.checker.utils.trace` when they are expanded. When it is not `"true"`, they expand to nothing. Check it with `(System/getProperty "typed.cljc.checker.utils.trace")`.

The lookup is dynamic, so you almost never need to restart the REPL for tracing. If the property is not `"true"`, set it in the REPL with `(System/setProperty "typed.cljc.checker.utils.trace" "true")`, then re-evaluate the traced form in its namespace, as in "Picking up changes" above. Re-evaluating the form expands the macro again.

## Experimenting with files on the classpath

`./scratchpad` is on the classpath of the running REPL (the `:scratchpad` alias in `deps.edn`, which `script/repl` uses). Typed Clojure needs real files on the classpath to check them, so put experiment namespaces there and `require` them from the REPL, instead of evaluating everything with `-e`. For example, `scratchpad/my/experiment.clj` is `my.experiment`.

- Keep namespaces well contained so they do not clash with the project's own namespaces or with each other. Use a distinctive prefix, such as `scratch.<topic>`.
- Avoid global side effects that change the semantics of normal unit tests: do not redefine checker behaviour, install extensions, or change global state that other namespaces rely on. Tests run in the same JVM as the REPL.
- Registering your own extensions under your own keywords or namespace is fine, for example a `defuspecial` for a function in your scratch namespace.
- Each nREPL module has its own `./scratchpad`, which its REPL loads. Put a scratch namespace in the scratchpad of the REPL you connect to.
- Remove what you added when you are done, with `remove-ns`, and delete the files you no longer need.

Things to know when using it:

- Reload what you changed: `(require 'ns.name :reload)`. Reloading does not remove vars that were deleted from a file, so `ns-unmap` them, or the old tests still run.
- A namespace that failed to load can be left half-defined. Later loads then fail with misleading errors such as "No namespace: ...". Use `remove-ns` to get a clean state.

# Changelog

When a change is notable to type checker users (a new or changed check, a fixed crash or false error, changed error messages), add a bullet for it to `next-release-changes.md` at the repo root. Write one line per change, in the same style as the existing bullets.
