# Testing typed.clojure.lsp in Neovim

The language server runs inside a JVM that you already have running. The editor
starts `bin/typedclojure-lsp`, which connects to that JVM's nREPL with babashka and
evaluates `(typed.clojure.lsp/start!)`. The nREPL's stdin and stdout then carry LSP.

```
Neovim ──stdio──▶ bin/typedclojure-lsp ──bb repl --connect──▶ nREPL JVM ──▶ typed.clojure.lsp/start!
                  (finds .nrepl-port)                   (typed checker runs here)
```

## What's where

| Piece | File | What it is |
|---|---|---|
| Entry | `typed/clojure.lsp/src/typed/clojure.lsp.clj` | `start!`, the function the REPL runs |
| Server | `typed/clojure.lsp/src/typed/clojure.lsp/server.clj` | initialize, initialized, didOpen, didSave, shutdown, exit |
| Framing | `typed/clojure.lsp/src/typed/clojure.lsp/protocol.clj` | `Content-Length` framing over a Reader and Writer |
| Checker | `typed/clojure.lsp/src/typed/clojure.lsp/runner.clj` | Runs `typed.clojure/check-dir-clj` and returns data |
| Classpath | `typed/clojure.lsp/src/typed/clojure.lsp/path.clj` | Which directories to check |
| Launcher | `typed/clojure.lsp/bin/typedclojure-lsp` | Finds `.nrepl-port`, or answers with an error |
| Neovim | `typed/clojure.lsp/nvim/typedclojure_lsp.lua` | Starts the server for `clojure` buffers |
| Unit tests | `typed/clojure.lsp/test/typed_test/clojure/lsp/*.clj` | Smoke tests, run in the REPL |

## 1. Start the nREPL

The `typed.clojure.lsp` source is not on the root `:test` alias, so add it with a
`-Sdeps` alias. Run this from the repo root:

```sh
clojure -Sdeps '{:aliases {:typedclojure-lsp {:extra-paths ["typed/clojure.lsp/src"]
                                       :extra-deps {cheshire/cheshire {:mvn/version "5.11.0"}}}}}' \
        -M:nREPL:test:typedclojure-lsp:spec-skip-macros:nREPL-runner
```

This writes `.nrepl-port` to the repo root. Leave it running.

Check it from another terminal before you involve Neovim:

```sh
bb repl --connect "$(cat .nrepl-port)" -e "(requiring-resolve 'typed.clojure.lsp/start!)"
```

This prints `#function[...]`. If it says `Could not locate typed/clojure.lsp`, the
classpath is missing `typed/clojure.lsp/src`. Restart the REPL with the command above.

## 2. Configure Neovim

Add this to your `init.lua`, or run `:luafile typed/clojure.lsp/nvim/typedclojure_lsp.lua` to try it.
Set `bin` if your checkout is somewhere else.

```lua
local bin = vim.fn.expand("~/Projects/typedclojure-local-dev/lsp/typed/clojure.lsp/bin/typedclojure-lsp")

vim.api.nvim_create_autocmd("FileType", {
  pattern = "clojure",
  callback = function(args)
    local root = vim.fs.root(args.buf, { "deps.edn", "project.clj", ".git" }) or vim.fn.getcwd()
    vim.lsp.start({ name = "typedclojure-lsp", cmd = { bin }, cmd_cwd = root, root_dir = root })
  end,
})
```

Watch the log while you test: `:LspLog` (or `:lua vim.cmd.edit(vim.lsp.get_log_path())`).

## 3. Test checklist

Open a file inside the repo's typed sources. Type checking covers the classpath
directories under the project root, so the file has to sit in one of them.
Put a deliberate error in a `^:typed.clojure` namespace, for example:

```clojure
(ns ^:typed.clojure typed.clojure.lsp.scratch
  (:require [typed.clojure :as t]))

(t/ann add1 [t/Int :-> t/Int])
(defn add1 [x] (inc x))
(add1 :not-an-int)
```

1. **Start.** `:LspInfo` shows `typedclojure-lsp` attached. `:LspLog` has an `initialize` response.
2. **Diagnostics on open.** The error appears in the gutter with the message
   "Function add1 could not be applied to arguments". It is an error (red `E`),
   with source `typedclojure`. Diagnostics are pushed by the server.
3. **Diagnostics on save.** Fix the call to `(add1 1)` and `:w`. The diagnostic clears.
   Put the error back and `:w`. It returns.
4. **Diagnostic under the cursor.** Move onto the error and `<C-w>d`, or `:lua vim.diagnostic.open_float()`.
5. **Clear.** Fix the error and save. The file's diagnostics go empty, not stale.
6. **Stop.** `:LspStop`. The `bb` process exits and the server ends. The nREPL is still up.
7. **Restart.** `:LspRestart`. Diagnostics come back for the open file.

Every notification is logged, and the log is the first place to look when
something is off.

### Expected log lines

- `initialize` request with `rootUri` set to your repo, and a response with
  `serverInfo.name = "typedclojure"`.
- `textDocument/publishDiagnostics` after `didOpen` and `didSave`.
  A file with no errors gets `diagnostics = []`.
- Notification from the server: `window/showMessage` only when no port was found.

## 4. Things that go wrong

**No `.nrepl-port` found.** The launcher searches the directory Neovim starts the
server in (the project root, via `cmd_cwd`) and its parents. Neovim shows the
message "no .nrepl-port found. Expected it at ..." and the initialize request fails.
Start the REPL from step 1, or `cd` to the directory that has the file.

**Server starts, then nothing happens.** The REPL can be running an old
classpath. Restart it from step 1. Or check the output of the nREPL terminal:
the checker prints its own text there.

**"typed.clojure.lsp: type checker threw".** The checker itself failed. The full
message is in the nREPL terminal's stderr. The server keeps running.

**Nothing on stdout but LSP.** The server logs to stderr. Anything else on
stdout breaks framing, so Neovim drops the connection. If that happens, look
for a `println` to `*out*` added in a namespace.

## 5. Unit tests (smoke, in the REPL)

These do not need Neovim. From the running REPL (or the root `:test` alias plus the
extra path), run:

```clojure
(require 'typed-test.clojure.lsp.protocol-test 'typed-test.clojure.lsp.server-test)
(clojure.test/run-tests 'typed-test.clojure.lsp.protocol-test 'typed-test.clojure.lsp.server-test)
```

From the command line, in `typed/clojure.lsp`, run `script/test` (it uses
`typed/clojure.lsp/deps.edn`).
