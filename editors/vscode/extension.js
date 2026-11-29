// Starts `aja lsp` for Aja files: diagnostics, hover, go to definition,
// references, completion, and outlines. Highlighting is the grammar in
// syntaxes/, which works without the server.
//
// "Aja: Restart Language Server" in the command palette stops the server
// and starts it again, with `aja.server.path` read afresh, so a rebuilt
// `aja` is picked up without reloading the window. Changing that setting
// restarts it too.

const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

let client;

/** Start the server, as `aja.server.path` says to run it. */
async function start() {
  const command = vscode.workspace.getConfiguration("aja").get("server.path") || "aja";
  client = new LanguageClient(
    "aja",
    "Aja",
    { command, args: ["lsp"] },
    { documentSelector: [{ scheme: "file", language: "aja" }] }
  );
  try {
    await client.start();
  } catch (error) {
    vscode.window.showErrorMessage(
      `Could not start the Aja language server (\`${command} lsp\`): ${error.message}. ` +
        "Install it with `cargo install --path crates/aja`, or set `aja.server.path`."
    );
  }
}

/** Stop the server, if it is running. */
async function stop() {
  const running = client;
  client = undefined;
  if (running) {
    // A server that never started can't be stopped; there is nothing to do.
    await running.stop().catch(() => {});
  }
}

async function restart() {
  await stop();
  await start();
  if (client && client.isRunning()) {
    vscode.window.setStatusBarMessage("Aja language server restarted", 3000);
  }
}

function activate(context) {
  // Shows the restart command in the palette once an Aja file has been
  // opened in this window.
  vscode.commands.executeCommand("setContext", "aja.active", true);
  context.subscriptions.push(
    vscode.commands.registerCommand("aja.restartServer", restart),
    vscode.workspace.onDidChangeConfiguration((e) => {
      if (e.affectsConfiguration("aja.server.path")) {
        restart();
      }
    }),
    { dispose: stop }
  );
  return start();
}

function deactivate() {
  return stop();
}

module.exports = { activate, deactivate };
