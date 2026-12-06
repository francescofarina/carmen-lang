# Carmen for VS Code

Open a saved `.carmen` file to get highlighting, completion, hover help, and syntax and include diagnostics from the Carmen language server. Open included files in the same window so the server can see their unsaved edits.

1. Install the Carmen CLI with `cargo install carmen-lang --locked` and check `carmen --version` in your terminal.
2. Clone the [language repository](https://github.com/francescofarina/carmen-lang)
   and check out the tag for that CLI version. In `editors/vscode`, run
   `bun install --frozen-lockfile` and `bun run package`.
3. In VS Code 1.90 or later, choose **Extensions → Install from VSIX…**
   and select the `.vsix` produced in `editors/vscode`. Trust the workspace
   to enable the extension.
4. Open a Carmen file and hover over `voice_lead` or `with_rhythm`.
   If VS Code cannot find the CLI, set **Carmen › Executable Path** to its
   absolute path in User Settings, then reload the window.

Use the integrated terminal to run `carmen score.carmen` or export a score with `carmen --export musicxml score.carmen score.musicxml`.

With the project entry open, choose **Carmen: Try Expression in Project** from the Command Palette. Select an expression to evaluate it directly or leave the selection empty to type one. The output opens in **Carmen Expressions**, using unsaved dependencies open in the same window.

Choose **Carmen: Audition Expression in Project** to hear a musical result from the same context. Press Play in the audition panel. Previews run locally and use the first 12 seconds of longer results.

To try both commands, [save the first score](../../docs/language_manual.md#export-a-score)
and open `phrase-fifth.carmen`. Try `theme |> transpose(12)` to hear the
same rhythm one octave higher.
