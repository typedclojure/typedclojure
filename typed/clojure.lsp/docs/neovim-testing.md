# Testing typed.clojure.lsp in Neovim

The language server runs inside a JVM that you already have running. The editor
starts `bin/typedclojure-lsp`, which finds `.nrepl-port` and asks that nREPL to evaluate
`typed.clojure.lsp/start!`, passing it two named pipes. The launcher copies the editor's
stdin into one pipe and the other pipe back to the editor's stdout, so the JVM never touches
the editor's stdio directly.

```
Neovim ──stdio──▶ bin/typedclojure-lsp ──exec──▶ bb -m typed.clojure.lsp.start.nrepl ──┬── bb repl --connect ──▶ nREPL JVM: start! (in-fifo, out-fifo)
                  (finds .nrepl-port)                                          │                         (typed checker runs here)
                                                                               └── stdin ⇄ named pipes ⇄ start! reader/writer
```

Why the pipes: an earlier version had the JVM read the launcher's stdin through
`bb repl --connect`. `bb` buffered the responses until stdin closed, so the editor never
got an `initialize` reply. The named pipes avoid that. Only `bb` runs outside the JVM:
it sends the eval and copies bytes, so no JVM sits in the editor's stdio path. The copy
loops flush after each chunk; `io/copy` only flushes at the end, which hides replies. Each message is flushed as it is written
(`protocol/write-message`). The `bb` process stays alive for the whole session, and the
session ends when the editor closes stdin or the server closes its output pipe.

## What's where

| Piece | File | What it is |
|---|---|---|
| Entry | `typed/clojure.lsp/src/typed/clojure.lsp.clj` | `start!`, the function the REPL runs |
| Server | `typed/clojure.lsp/src/typed/clojure.lsp/server.clj` | initialize, initialized, didOpen, didSave, shutdown, exit |
| Framing | `typed/clojure.lsp/src/typed/clojure.lsp/protocol.clj` | `Content-Length` framing over a Reader and Writer |
| Checker | `typed/clojure.lsp/src/typed/clojure.lsp/runner.clj` | Runs `typed.clojure/check-dir-clj` and returns data |
| Classpath | `typed/clojure.lsp/src/typed/clojure.lsp/path.clj` | Which directories to check |
| Launcher | `typed/clojure.lsp/bin/typedclojure-lsp` | A bash shim that runs `exec bb -m typed.clojure.lsp.start.nrepl` |
| Babashka script | `typed/clojure.lsp.start.nrepl/src/typed/clojure/lsp/start/nrepl.clj` | Finds `.nrepl-port`, creates named pipes, relays stdio, or answers with an error |
| Neovim | `typed/clojure.lsp/nvim/typedclojure_lsp.lua` | Starts the server for `clojure` buffers |
| Unit tests | `typed/clojure.lsp/test/typed_test/clojure/lsp/*.clj` | Smoke tests, run in the REPL |

## 1. Start the nREPL

Run `./script/repl` from the repo root. This writes `.nrepl-port` to the repo root. Leave it running.

Check it from another terminal before you involve Neovim:

```sh
bb repl --connect "$(cat .nrepl-port)" -e "(requiring-resolve 'typed.clojure.lsp/start!)"
```

This prints `#'typed.clojure.lsp/start!`. If it says `Could not locate typed/clojure.lsp`, the
classpath is missing `typed/clojure.lsp/src`. Restart the REPL with the command above.

To check the launcher without an editor, hold stdin open and send `initialize`. The reply
should arrive within a second, while stdin is still open:

```sh
( printf 'Content-Length: 58\r\n\r\n{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}'; sleep 5 ) \
  | typed/clojure.lsp/bin/typedclojure-lsp
```

## 2. Configure Neovim

Run `:luafile typed/clojure.lsp/nvim/typedclojure_lsp.lua` to try it.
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
7. **Restart.** `:lsp stop typedclojure-lsp`. Diagnostics come back for the open file.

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
