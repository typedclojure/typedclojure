# Example project for typedclojure-lsp

A normal project that runs the typed.clojure language server. `bb.edn` is at the project root,
and it depends on the connector through a `:local/root` path.

- [bb.edn](bb.edn) defines the `:typedclojure-lsp` task, which starts the server.
- [.typedclojure-lsp/start](.typedclojure-lsp/start) is the script the editor runs. It runs that task from the project root.
- [deps.edn](deps.edn) declares the project's Clojure dependencies and a `:nREPL` alias.
- [src/typed_example/bad_call.clj](src/typed_example/bad_call.clj) has one type error for the server to report.

## Usage

1. Start a JVM nREPL in this directory. It writes `.nrepl-port` here:

   ```sh
   clojure -M:dev:nREPL
   ```

2. Configure your editor to run `.typedclojure-lsp/start`. For Neovim, add this to `init.lua`:

   This needs Neovim 0.11 or later.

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

   To run the server by hand, from this directory: `.typedclojure-lsp/start`. It reads LSP
   messages from stdin, so this is only useful for testing.

3. Open `src/typed_example/bad_call.clj`. The error on `add1` should appear as a diagnostic.

If the start script can't find `.nrepl-port`, it replies with an error that names the directory it expected.

## Notes

- The connector sits at `../../typed/clojure.lsp.start.nrepl`, so this example works only inside this repository.
- Do not put this project under a directory that has its own `.nrepl-port`. The task would then connect to that nREPL instead.
