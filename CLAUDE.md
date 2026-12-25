# Working with the running Clojure system

A Clojure nREPL is usually already running for this project, on the port in `.nrepl-port` at the repo root. Use it. Do not start a new `clojure`/`clj`/`lein` JVM to evaluate code or run tests: starting one is slow.

Evaluate code in the running system with:

```
bb repl --connect "localhost:$(cat .nrepl-port)" -e '(...)'
```

For longer code, put it in a file in the scratchpad and pass `-e "$(cat file.clj)"`.

Things to know when using it:

- Reload what you changed: `(require 'ns.name :reload)`. Reloading does not remove vars that were deleted from a file, so `ns-unmap` them, or the old tests still run.
- A namespace that failed to load can be left half-defined. Later loads then fail with misleading errors such as "No namespace: ...". Use `remove-ns` to get a clean state.
- Tests for the LSP: `(clojure.test/run-tests 'typed-test.clojure.lsp.server-test 'typed-test.clojure.lsp.forms-test 'typed-test.clojure.lsp.protocol-test)` after requiring them.
