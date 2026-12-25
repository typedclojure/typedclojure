# Testing typed.clojure.lsp in Neovim

The language server runs inside a JVM that you already have running. Each project that uses
it has a `.typedclojure-lsp/start` script. The editor runs that script, which runs the
`:typedclojure-lsp` task in the project's `bb.edn`.

```
Neovim ──stdio──▶ .typedclojure-lsp/start ──exec──▶ bb typedclojure-lsp ──┬── nREPL client ──▶ nREPL JVM: start! (streams on a socket)
                  (cd to project root)              (finds .nrepl-port)   │                    (typed checker runs here)
                                                                          └── stdin ⇄ loopback socket (127.0.0.1) ⇄ start! reader/writer
```

The task finds `.nrepl-port` in the project directory or one of its parents. It opens a
`ServerSocket` on `127.0.0.1` on a free port, then evaluates `typed.clojure.lsp/start!` through the
nREPL client library (`nrepl.core`), with no `bb repl` subprocess. The evaluated code connects
back to that port and passes the socket's streams to `start!`. The task copies the editor's stdin
into the socket and the socket's output back to the editor's stdout, so the JVM never touches the
editor's stdio directly.
Each copy loop flushes after every chunk, so replies reach the editor as they are written.

## Setting up a project

A project needs three things:

1. A `bb.edn` that depends on the connector and defines the task.
   See [`example-projects/typedclojure-lsp/bb.edn`](../../../example-projects/typedclojure-lsp/bb.edn):

   ```clj
   {:deps {org.typedclojure/typed.clojure.lsp.start.nrepl
           {:local/root "../../typed/clojure.lsp.start.nrepl"}}
    :tasks {typedclojure-lsp {:requires ([typed.clojure.lsp.start.nrepl])
                              :task (typed.clojure.lsp.start.nrepl/-main)}}}
   ```

   Outside this repository, use a git dependency with `:deps/root "typed/clojure.lsp.start.nrepl"`.

2. A `.typedclojure-lsp/start` script that runs the task from the project root:

   ```sh
   #!/usr/bin/env bash
   root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
   cd "$root" && exec bb typedclojure-lsp "$@"
   ```

   Make it executable with `chmod +x .typedclojure-lsp/start`.

3. A running nREPL in the project. It writes `.nrepl-port`, which the task finds.

This repository dogfoods the setup. Its `bb.edn` is in `dev/`, so its start script is
[`.typedclojure-lsp/start`](../../../.typedclojure-lsp/start) at the root and runs the task from `dev/`.

## What's where

| Piece | File | What it is |
|---|---|---|
| Entry | `typed/clojure.lsp/src/typed/clojure/lsp.clj` | `start!`, the function the REPL runs |
| Server | `typed/clojure.lsp/src/typed/clojure/lsp/server.clj` | initialize, didOpen, didChange, didSave, didClose, shutdown, exit |
| Forms | `typed/clojure.lsp/src/typed/clojure/lsp/forms.clj` | Applies incremental edits to a document, and finds the top-level form an edit touched |
| Framing | `typed/clojure.lsp/src/typed/clojure/lsp/protocol.clj` | `Content-Length` framing over a Reader and Writer |
| Checker | `typed/clojure.lsp/src/typed/clojure/lsp/runner.clj` | Runs `check-ns` on the namespace in one file, or `check-form-info` on one top-level form, and returns data |
| Connector | `typed/clojure.lsp.start.nrepl/src/typed/clojure/lsp/start/nrepl.clj` | Finds `.nrepl-port`, opens a loopback socket, relays stdio, or answers with an error. `-main` is the task |
| Task glue | `dev/bb.edn` (this repo), `example-projects/typedclojure-lsp/bb.edn` | Depends on the connector and defines `:typedclojure-lsp` |
| Start script | `.typedclojure-lsp/start` | Runs the task from the project root |
| Neovim | `typed/clojure.lsp/nvim/typedclojure_lsp.lua` | Starts each project's start script for `clojure` buffers |
| Unit tests | `typed/clojure.lsp/test/typed_test/clojure/lsp/*.clj` | Smoke tests, run in the REPL |
| Connector tests | `typed/clojure.lsp.start.nrepl/test/typed_test/clojure/lsp/start/nrepl.clj` | Framing and port lookup. Run with `script/test-bb` |

## 1. Start the nREPL

Run `./script/repl` from the repo root. This writes `.nrepl-port` to the repo root. Leave it running.

Check it from another terminal before you involve Neovim:

```sh
bb repl --connect "$(cat .nrepl-port)" -e "(requiring-resolve 'typed.clojure.lsp/start!)"
```

This prints `#'typed.clojure.lsp/start!`. If it says `Could not locate typed/clojure.lsp`, the
classpath is missing `typed/clojure.lsp/src`. Restart the REPL.

To check the start script without an editor, hold stdin open and send `initialize`. The reply
should arrive within a second, while stdin is still open:

```sh
( printf 'Content-Length: 58\r\n\r\n{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}'; sleep 5 ) \
  | .typedclojure-lsp/start
```

## 2. Configure Neovim

Run `:luafile typed/clojure.lsp/nvim/typedclojure_lsp.lua` to try it, or add it to your `init.lua`.
This uses `vim.lsp.config` and `vim.lsp.enable`, so it needs Neovim 0.11 or later.

```lua
vim.lsp.config("typedclojure-lsp", {
  cmd = function(dispatchers, config)
    return vim.lsp.rpc.start({ config.root_dir .. "/.typedclojure-lsp/start" }, dispatchers, {
      cwd = config.root_dir,
    })
  end,
  filetypes = { "clojure" },
  root_dir = function(bufnr, on_dir)
    on_dir(vim.fs.root(bufnr, { ".typedclojure-lsp", "bb.edn", "deps.edn", ".git" }) or vim.fn.getcwd())
  end,
})

vim.lsp.enable("typedclojure-lsp")
```

Watch the log while you test: `:log lsp`.

## 3. Test checklist

Open `typed/clojure.lsp/test-resources/typed_test/clojure/lsp/bad_call.clj` in neovim.

1. **Start.** `:checkhealth vim.lsp` shows `typedclojure-lsp` attached. `:log lsp` has an `initialize` response.
2. **Diagnostics on open.** The error appears in the gutter with the message
   "Function add1 could not be applied to arguments". It is an error (red `E`),
   with source `typedclojure`. Diagnostics are pushed by the server.
3. **Diagnostics on save.** Fix the call to `(add1 1)` and `:w`. The diagnostic clears.
   Put the error back and `:w`. It returns.
4. **Diagnostic under the cursor.** Move onto the error and `<C-w>d`, or `:lua vim.diagnostic.open_float()`.
5. **Clear.** Fix the error and save. The file's diagnostics go empty, not stale.
6. **Stop.** `:lsp stop typedclojure-lsp`. The `bb` process exits and the server ends. The nREPL is still up.
7. **Restart.** Open the file again. Diagnostics come back for the open file.

Every notification is logged, and the log is the first place to look when something is off.

Try the same checklist in [`example-projects/typedclojure-lsp`](../../../example-projects/typedclojure-lsp),
which has its own start script and a type error in `src/typed_example/bad_call.clj`.

### Expected log lines

- `initialize` request with `rootUri` set to your project, and a response with
  `serverInfo.name = "typedclojure"`.
- `textDocument/publishDiagnostics` after `didOpen` and `didSave`.
  A file with no errors gets `diagnostics = []`.
- `textDocument/publishDiagnostics` after `didChange`, for the top-level form the edit touched.
  The diagnostics of the file's other forms stay, until a `didSave` checks the whole namespace.
  An edit that is still typing an unbalanced form is not checked until the form closes.
- `window/showMessage` only when no `.nrepl-port` was found.

## 4. Things that go wrong

**No `.nrepl-port` found.** The task searches the project directory (the start script's
`cmd_cwd`) and its parents. The editor shows "no .nrepl-port found. Expected it at ..." and the
initialize request fails. Start the REPL from step 1, or move the project so that a parent
directory does not hide the one you want.

**The project is under a directory with its own `.nrepl-port`.** The task connects to that
nREPL, not the one you expected. Keep the project out of that directory tree, or delete the stray file.

**Server starts, then nothing happens.** The REPL can be running an old
classpath. Restart it from step 1. Or check the output of the nREPL terminal:
the checker prints its own text there.

**"typed.clojure.lsp: type checker threw".** The checker itself failed. The full
message is in the nREPL terminal's stderr. The server keeps running.

**Nothing on stdout but LSP.** The server logs to stderr. Anything else on
stdout breaks framing, so Neovim drops the connection. If that happens, look
for a `println` to `*out*` added in a namespace.
