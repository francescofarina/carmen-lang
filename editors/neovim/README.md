# Carmen for Neovim

Install the matching Carmen CLI and use Neovim 0.11 or later. Clone the language repository, then add its editor directory to your runtime path in `init.lua` and enable the server.

```lua
vim.opt.rtp:prepend(vim.fn.expand("~/code/carmen-lang/editors/neovim"))
vim.lsp.enable("carmen")
```

Set the directory to the actual location of your clone. If the CLI is outside your `PATH`, put `vim.lsp.config("carmen", { cmd = { "/path/to/carmen", "--lsp" } })` before the enable call.

Open a `.carmen` file. Press `K` over a built-in for help and use `Ctrl-X Ctrl-O` in Insert mode for completion. The runtime supplies highlighting, and the language server supplies syntax and include diagnostics. Open an included file in the same Neovim instance to include its unsaved changes in diagnostics.

From the entry buffer, try `:CarmenEvaluate` and enter a Carmen expression. It evaluates against the entry and its open unsaved includes, and shows the result in a floating window.

Save the [first score](../../docs/language_manual.md#export-a-score) as
`phrase-fifth.carmen`, then try `:CarmenAudition theme |> transpose(12)`
from its entry buffer. You can also run `:CarmenAudition` and type the
expression at the prompt. Audio uses macOS’s `afplay` or `ffplay` on other
systems. Previews run locally and use the first 12 seconds of longer results.

Open the [Suspension Study](../../examples/suspension-study.carmen) and
use `:CarmenEvaluate positions;` to inspect the attack, hold and release
states at each bar and beat. To hear the second realization, enter this
command from the entry buffer.

```vim
:CarmenAudition solve_passage(reading, voices, 2, 4, domains, rules, prefer=[favor_written], alternative=2);
```

The excerpt preview starts at the beginning of the score. Set the first
value of `control realization` to `2`, then export the complete score
with the CLI to hear the full cadence.

Use `:CarmenTryPassage` to select a player, movement and bars. Enter an
expression using `phrase` for the chosen voice, then play the original
or trial from the menu. **Keep Trial** updates the entry buffer and can
be undone with `u`.
