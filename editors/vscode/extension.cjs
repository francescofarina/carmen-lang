const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

let client;

async function activate(context) {
  const command = vscode.workspace.getConfiguration("carmen").get("executablePath").trim() || "carmen";
  client = new LanguageClient(
    "carmen",
    "Carmen",
    { command, args: ["--lsp"] },
    { documentSelector: [{ scheme: "file", language: "carmen" }] },
  );
  const results = vscode.window.createOutputChannel("Carmen Expressions");
  let panel;
  let latestAudition = 0;
  const run = async (command) => {
    const editor = vscode.window.activeTextEditor;
    if (!editor || editor.document.languageId !== "carmen" || !client.isRunning()) {
      vscode.window.showErrorMessage("Open the Carmen entry file and start the language server first.");
      return;
    }
    const selected = editor.document.getText(editor.selection).trim();
    const expression = selected || await vscode.window.showInputBox({
      prompt: "Evaluate in the active Carmen entry file, including its open unsaved dependencies",
    });
    if (!expression?.trim()) return;
    const audition = command === "carmen.audition";
    const revision = audition ? ++latestAudition : 0;
    try {
      const value = await client.sendRequest("workspace/executeCommand", {
        command, arguments: [editor.document.uri.toString(), expression],
      });
      if (audition) {
        if (revision !== latestAudition) return;
        if (!panel) {
          panel = vscode.window.createWebviewPanel("carmenAudition", "Carmen Audition", vscode.ViewColumn.Beside);
          panel.onDidDispose(() => { panel = undefined; });
          context.subscriptions.push(panel);
        } else {
          panel.reveal();
        }
        const audio = Buffer.from(value.wav).toString("base64");
        panel.webview.html = `<!doctype html><html lang="en"><head><meta charset="utf-8">
          <meta http-equiv="Content-Security-Policy" content="default-src 'none'; media-src data:">
          <title>Carmen Audition</title></head><body>
          <p>${value.truncated ? "First 12 seconds of the expression" : "Expression preview"}</p>
          <audio controls aria-label="Carmen expression preview" src="data:audio/wav;base64,${audio}"></audio>
          </body></html>`;
      } else {
        results.appendLine(value);
        results.show(true);
      }
    } catch (error) {
      if (audition && revision !== latestAudition) return;
      vscode.window.showErrorMessage(error.message);
    }
  };
  const tryPassage = async () => {
    const editor = vscode.window.activeTextEditor;
    if (!editor || editor.document.languageId !== "carmen" || !client.isRunning()) {
      vscode.window.showErrorMessage("Open the Carmen project entry first.");
      return;
    }
    const document = editor.document;
    const version = document.version;
    const voice = await vscode.window.showInputBox({ prompt: "Player name or ID" });
    if (!voice) return;
    const bars = await vscode.window.showInputBox({
      prompt: "Movement, first bar and last bar",
      value: "1:5-6",
      validateInput: (value) => /^\d+:\d+-\d+$/.test(value) ? null : "Use movement:first-last, for example 1:5-6.",
    });
    if (!bars) return;
    const [movement, first, last] = bars.split(/[:-]/).map(Number);
    const expression = await vscode.window.showInputBox({
      prompt: "Transform the selected voice using phrase",
      value: "phrase |> transpose(7)",
    });
    if (!expression?.trim()) return;
    try {
      const trial = await client.sendRequest("workspace/executeCommand", {
        command: "carmen.tryPassage",
        arguments: [document.uri.toString(), { voice, movement, first, last, expression }],
      });
      const audition = vscode.window.createWebviewPanel("carmenTrial", "Carmen Passage Trial", vscode.ViewColumn.Beside);
      context.subscriptions.push(audition);
      const audio = (label, bytes) => `<p>${label}</p><audio controls aria-label="${label}" src="data:audio/wav;base64,${Buffer.from(bytes).toString("base64")}"></audio>`;
      audition.webview.html = `<!doctype html><html lang="en"><head><meta charset="utf-8">
        <meta http-equiv="Content-Security-Policy" content="default-src 'none'; media-src data:">
        <title>Carmen Passage Trial</title></head><body>
        ${audio("Original", trial.before)}${audio("Trial", trial.after)}
        ${trial.truncated ? "<p>First 12 seconds of the selected bars</p>" : ""}
        </body></html>`;
      const keep = await vscode.window.showInformationMessage("Listen to both takes in Carmen Passage Trial.", "Keep Trial");
      if (keep !== "Keep Trial") return;
      if (document.version !== version || trial.version !== version || document.isClosed) {
        vscode.window.showErrorMessage("The entry changed. Preview the trial again.");
        return;
      }
      const applied = await editor.edit((edit) => edit.replace(
        new vscode.Range(document.positionAt(0), document.positionAt(document.getText().length)), trial.source,
      ));
      if (!applied) vscode.window.showErrorMessage("Carmen could not edit the entry. Preview the trial again.");
    } catch (error) {
      vscode.window.showErrorMessage(error.message);
    }
  };
  context.subscriptions.push(
    results,
    vscode.commands.registerCommand("carmen.evaluate", () => run("carmen.evaluate")),
    vscode.commands.registerCommand("carmen.audition", () => run("carmen.audition")),
    vscode.commands.registerCommand("carmen.tryPassage", tryPassage),
  );
  try {
    await client.start();
  } catch {
    const action = await vscode.window.showErrorMessage(
      "Carmen could not start. Install the Carmen CLI or check its executable path.",
      "Open Carmen Settings",
    );
    if (action) {
      await vscode.commands.executeCommand("workbench.action.openSettings", "carmen.executablePath");
    }
  }
}

function deactivate() {
  return client?.stop();
}

module.exports = { activate, deactivate };
