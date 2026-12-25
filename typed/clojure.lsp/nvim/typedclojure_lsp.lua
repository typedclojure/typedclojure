-- typed.clojure.lsp for Neovim. Add this to your init.lua, or run `:luafile` on it to try it.
-- Set `bin` to the bin/typedclojure-lsp script in your checkout.
local bin = vim.fn.expand("~/Projects/typedclojure-local-dev/lsp/typed/clojure.lsp/bin/typedclojure-lsp")

vim.api.nvim_create_autocmd("FileType", {
  pattern = "clojure",
  callback = function(args)
    local root = vim.fs.root(args.buf, { "deps.edn", "project.clj", ".git" }) or vim.fn.getcwd()
    vim.lsp.start({
      name = "typedclojure-lsp",
      -- bin looks for .nrepl-port in this directory and its parents.
      cmd = { bin },
      cmd_cwd = root,
      root_dir = root,
    })
  end,
})
