-- typed.clojure.lsp for Neovim. Add this to your init.lua, or run `:luafile` on it to try it.
-- Each project starts the server with its own .typedclojure-lsp/start script.
vim.api.nvim_create_autocmd("FileType", {
  pattern = "clojure",
  callback = function(args)
    local root = vim.fs.root(args.buf, { ".typedclojure-lsp", "bb.edn", "deps.edn", ".git" }) or vim.fn.getcwd()
    vim.lsp.start({
      name = "typedclojure-lsp",
      cmd = { root .. "/.typedclojure-lsp/start" },
      cmd_cwd = root,
      root_dir = root,
    })
  end,
})
