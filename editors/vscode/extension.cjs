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
  context.subscriptions.push(results, vscode.commands.registerCommand("carmen.evaluate", async () => {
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
    try {
      const value = await client.sendRequest("workspace/executeCommand", {
        command: "carmen.evaluate", arguments: [editor.document.uri.toString(), expression],
      });
      results.appendLine(value);
      results.show(true);
    } catch (error) {
      vscode.window.showErrorMessage(error.message);
    }
  }));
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
