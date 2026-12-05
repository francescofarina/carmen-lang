const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

let client;

async function activate() {
  const command = vscode.workspace.getConfiguration("carmen").get("executablePath").trim() || "carmen";
  client = new LanguageClient(
    "carmen",
    "Carmen",
    { command, args: ["--lsp"] },
    { documentSelector: [{ scheme: "file", language: "carmen" }] },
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
