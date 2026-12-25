# Example project for typedclojure-lsp

A normal project that runs the typed.clojure language server. `bb.edn` is at the project root,
and it depends on the nREPL connector through a `:local/root` path.

- [bb.edn](bb.edn) defines the `:typedclojure-lsp` task, which starts the server.
- [deps.edn](deps.edn) declares the project's Clojure dependencies and a `:nREPL` alias.
- [src/typed_example/bad_call.clj](src/typed_example/bad_call.clj) has one type error for the server to report.

## Usage

1. Start a JVM nREPL in this directory. It writes `.nrepl-port` here:

   ```sh
   clojure -M:dev:nREPL
   ```

2. Start the language server from this directory. The editor runs this command, so run it by hand only to test:

   ```sh
   bb typedclojure-lsp
   ```

   The task searches for `.nrepl-port` in this directory and its parents. If none is found,
   it prints the directory it expected and exits with an error.

3. Configure Neovim to start the server for `clojure` buffers, from the project root:

   ```lua
   vim.api.nvim_create_autocmd("FileType", {
     pattern = "clojure",
     callback = function(args)
       local root = vim.fs.root(args.buf, { "bb.edn", "deps.edn", ".git" }) or vim.fn.getcwd()
       vim.lsp.start({
         name = "typedclojure-lsp",
         cmd = { "bb", "typedclojure-lsp" },
         cmd_cwd = root,
         root_dir = root,
       })
     end,
   })
   ```

Open `src/typed_example/bad_call.clj`. The error on `add1` should appear as a diagnostic.

## Notes

- The connector sits at `../../typed/clojure.lsp.start.nrepl`, so this example works only inside this repository.
- Do not put this project under a directory that has its own `.nrepl-port`. The task would then connect to that nREPL instead.
