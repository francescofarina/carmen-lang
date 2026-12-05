# Carmen for Neovim

Install the matching Carmen CLI and use Neovim 0.11 or later. Clone the language repository, then add its editor directory to your runtime path in `init.lua` and enable the server.

```lua
vim.opt.rtp:prepend(vim.fn.expand("~/code/carmen-lang/editors/neovim"))
vim.lsp.enable("carmen")
```

Set the directory to the actual location of your clone. If the CLI is outside your `PATH`, put `vim.lsp.config("carmen", { cmd = { "/path/to/carmen", "--lsp" } })` before the enable call.

Open a `.carmen` file. Press `K` over a built-in for help and use `Ctrl-X Ctrl-O` in Insert mode for completion. The language server also supplies highlighting and syntax and include diagnostics. Open an included file in the same Neovim instance to include its unsaved changes in diagnostics.

From the entry buffer, try `:CarmenEvaluate` and enter a Carmen expression. It evaluates against the entry and its open unsaved includes, and shows the result in a floating window.
