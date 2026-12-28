# Working with the running Clojure system

A Clojure nREPL is usually already running for this project, on the port in `.nrepl-port` at the repo root. Use it. Sometimes only a submodule's REPL is running, so there is no `.nrepl-port` at the root. To find the running REPLs, search for the file recursively: `find . -name .nrepl-port -not -path '*/node_modules/*'`. Use the one for the code you are working on, which is the nearest one above it or in its own directory. Do not start a new `clojure`/`clj`/`lein` JVM to evaluate code or run tests: starting one is slow.

Evaluate code in the running system with:

```
bb repl --connect "localhost:$(cat .nrepl-port)" -e '(...)'
```

For longer code, put it in a file in the scratchpad and pass `-e "$(cat file.clj)"`.

## Restarting the root REPL after dep or module changes

Adding deps or creating a new module needs a REPL restart. If you change deps (`deps.edn`, a module's deps) or create a new module, and the user has a root REPL running (`.nrepl-port` at the repo root), restart the REPLs by running `script/restart-repls`. It asks every running nREPL (the root one and those in `typed/*` modules that have a `.nrepl-port`) to exit with the code in `script/restart-exit-code`. Each `script/repl` then reruns its whole startup (selmer and dev project regeneration, then the REPL) and starts a fresh REPL on a new port. Wait for the new `.nrepl-port` before evaluating anything. The "connection lost" error printed for each REPL is expected.

Every `script/repl` uses `script/restart-loop.sh`, which reruns it only when it exits with that code. A failing regeneration step exits 1, so it never looks like a restart request. Do not restart a submodule's REPL this way unless it is the one for the code you changed.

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
