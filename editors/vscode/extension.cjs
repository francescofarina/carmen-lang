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
  context.subscriptions.push(
    results,
    vscode.commands.registerCommand("carmen.evaluate", () => run("carmen.evaluate")),
    vscode.commands.registerCommand("carmen.audition", () => run("carmen.audition")),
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
