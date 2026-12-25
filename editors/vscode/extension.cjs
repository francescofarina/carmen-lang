const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");
const { execFile } = require("child_process");
const path = require("path");

let client;

function carmenExecutable() {
  return vscode.workspace.getConfiguration("carmen").get("executablePath").trim() || "carmen";
}

function statementAtCursor(editor) {
  const line = editor.document.lineAt(editor.selection.active.line).text.trim();
  if (!line || line.startsWith("//")) return "";
  return line;
}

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
    const cursorLine = statementAtCursor(editor);
    const expression = selected || cursorLine || await vscode.window.showInputBox({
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
        const audio = value.wav;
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
      const audio = (label, wav) => `<p>${label}</p><audio controls aria-label="${label}" src="data:audio/wav;base64,${wav}"></audio>`;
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
  const formatDocument = async () => {
    const editor = vscode.window.activeTextEditor;
    if (!editor || editor.document.languageId !== "carmen") return;
    const edits = await vscode.commands.executeCommand(
      "vscode.executeFormatDocumentProvider",
      editor.document.uri,
      { tabSize: 4, insertSpaces: true },
    );
    if (Array.isArray(edits) && edits.length > 0) {
      const workspaceEdit = new vscode.WorkspaceEdit();
      workspaceEdit.set(editor.document.uri, edits);
      await vscode.workspace.applyEdit(workspaceEdit);
    }
  };

  const showFunctionCatalog = async () => {
    execFile(carmenExecutable(), ["--functions"], (err, stdout) => {
      if (err) {
        vscode.window.showErrorMessage(err.message);
        return;
      }
      const items = stdout
        .split(/\r?\n/)
        .map((line) => line.trim())
        .filter(Boolean)
        .map((line) => {
          const [left, ...rest] = line.split("  ");
          return { label: left, description: rest.join("  ") };
        });
      vscode.window.showQuickPick(items, { placeHolder: "Carmen Function Catalog" }).then((picked) => {
        const editor = vscode.window.activeTextEditor;
        if (picked && editor && editor.document.languageId === "carmen") {
          const sig = picked.label.replace(/^\[[^\]]+\]\s*/, "");
          const name = sig.split("(")[0];
          editor.insertSnippet(new vscode.SnippetString(`${name}($0)`));
        }
      });
    });
  };

  const exportScore = async (format, ext, filterName, label) => {
    const editor = vscode.window.activeTextEditor;
    if (!editor || editor.document.languageId !== "carmen") return;
    if (editor.document.isUntitled) {
      vscode.window.showWarningMessage(`Save the Carmen file before exporting ${label}.`);
      return;
    }
    await editor.document.save();
    const inputPath = editor.document.uri.fsPath;
    const defaultUri = vscode.Uri.file(
      path.join(path.dirname(inputPath), `${path.basename(inputPath, ".carmen")}${ext}`),
    );
    const target = await vscode.window.showSaveDialog({
      defaultUri,
      filters: { [filterName]: [ext.replace(/^\./, "").split(".").pop()] },
    });
    if (!target) return;
    execFile(carmenExecutable(), ["--export", format, inputPath, target.fsPath], (err) => {
      if (err) vscode.window.showErrorMessage(err.message);
      else vscode.window.showInformationMessage(`Exported ${label} to ${target.fsPath}`);
    });
  };

  const exportMidiMpe = () => exportScore("midi-mpe", ".mpe.mid", "MIDI Files", "MIDI (MPE)");
  const exportDawproject = () =>
    exportScore("dawproject", ".dawproject", "DAWproject Files", "DAWproject");

  const copyMcpConfig = async () => {
    const config = {
      mcpServers: {
        carmen: {
          command: carmenExecutable(),
          args: ["--mcp"],
        },
      },
    };
    await vscode.env.clipboard.writeText(JSON.stringify(config, null, 2));
    vscode.window.showInformationMessage("Copied Carmen MCP server configuration to clipboard.");
  };

  context.subscriptions.push(
    results,
    vscode.commands.registerCommand("carmen.evaluate", () => run("carmen.evaluate")),
    vscode.commands.registerCommand("carmen.audition", () => run("carmen.audition")),
    vscode.commands.registerCommand("carmen.tryPassage", tryPassage),
    vscode.commands.registerCommand("carmen.formatDocument", formatDocument),
    vscode.commands.registerCommand("carmen.showFunctionCatalog", showFunctionCatalog),
    vscode.commands.registerCommand("carmen.exportMidiMpe", exportMidiMpe),
    vscode.commands.registerCommand("carmen.exportDawproject", exportDawproject),
    vscode.commands.registerCommand("carmen.copyMcpConfig", copyMcpConfig),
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
