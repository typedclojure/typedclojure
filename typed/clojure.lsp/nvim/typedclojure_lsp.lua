-- typed.clojure.lsp for Neovim 0.11+. Add this to your init.lua, or run `:luafile` on it to try it.
-- Each project starts the server with its own .typedclojure-lsp/start script.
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
