// MiniML VS Code extension: starts `minml lsp` and connects to it.
// The server speaks LSP over stdin/stdout; its logs go to stderr, which
// VS Code shows in the "MiniML" output channel.

const vscode = require("vscode");
const { LanguageClient, TransportKind } = require("vscode-languageclient/node");

/** @type {LanguageClient | undefined} */
let client;

/** The configured executable; "minml" means "look it up on PATH". */
function serverPath() {
  const configured = vscode.workspace
    .getConfiguration("minml")
    .get("serverPath", "minml");
  return configured && configured.trim() !== "" ? configured.trim() : "minml";
}

function startClient() {
  const command = serverPath();
  const serverOptions = {
    command,
    args: ["lsp"],
    transport: TransportKind.stdio,
  };
  const clientOptions = {
    documentSelector: [{ scheme: "file", language: "miniml" }],
    outputChannelName: "MiniML",
  };
  client = new LanguageClient("minml", "MiniML", serverOptions, clientOptions);
  client.start().catch((err) => {
    vscode.window.showErrorMessage(
      `MiniML: could not start "${command} lsp" (${err.message}). ` +
        'Set "minml.serverPath" to the minml executable.'
    );
  });
}

async function stopClient() {
  if (client) {
    const old = client;
    client = undefined;
    try {
      await old.stop();
    } catch (_err) {
      // The server may already be gone; nothing more to do.
    }
  }
}

async function activate(context) {
  startClient();
  context.subscriptions.push(
    vscode.workspace.onDidChangeConfiguration(async (event) => {
      if (event.affectsConfiguration("minml.serverPath")) {
        await stopClient();
        startClient();
      }
    })
  );
}

function deactivate() {
  return stopClient();
}

module.exports = { activate, deactivate };
