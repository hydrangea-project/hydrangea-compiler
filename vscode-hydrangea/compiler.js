"use strict";

// Checking and running Hydrangea files with the compiler.

const { execFile } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const vscode = require("vscode");

const CHECK_TIMEOUT_MS = 60_000;

/** The nearest ancestor of `start` that holds hydrangea.cabal, if any. */
function findCheckout(start) {
  let dir = start;
  for (;;) {
    if (fs.existsSync(path.join(dir, "hydrangea.cabal"))) {
      return dir;
    }
    const parent = path.dirname(dir);
    if (parent === dir) {
      return undefined;
    }
    dir = parent;
  }
}

function execute(command, args, options) {
  return new Promise((resolve) => {
    execFile(command, args, options, (error, stdout, stderr) =>
      resolve({ error, stdout, stderr })
    );
  });
}

/**
 * Where to run the compiler for a file, and which binary: the configured path,
 * else the build in the enclosing checkout, else `hydrangea-compiler` on PATH.
 * The checkout is the working directory because the compiler finds its C
 * runtime relative to it.
 */
async function locateCompiler(document) {
  const fileDir = path.dirname(document.uri.fsPath);
  const checkout = findCheckout(fileDir);
  const cwd = checkout ?? fileDir;
  const configured = vscode.workspace
    .getConfiguration("hydrangea", document.uri)
    .get("compilerPath");

  if (configured) {
    return { command: configured, cwd };
  }

  // Asking cabal reads project files, so only do it in a trusted workspace.
  if (checkout && vscode.workspace.isTrusted) {
    const { error, stdout } = await execute(
      "cabal",
      ["list-bin", "hydrangea-compiler"],
      { cwd: checkout }
    );
    const binary = stdout.trim();
    if (!error && fs.existsSync(binary)) {
      return { command: binary, cwd };
    }
  }

  return { command: "hydrangea-compiler", cwd };
}

function toDiagnostic(document, item) {
  let range;
  if (item.line === undefined) {
    range = document.lineAt(0).range;
  } else {
    range = document.validateRange(
      new vscode.Range(
        item.line - 1,
        item.column - 1,
        item.endLine - 1,
        item.endColumn - 1
      )
    );
    // An error at the end of a line or file would otherwise be invisible.
    if (range.isEmpty && range.start.character > 0) {
      range = new vscode.Range(range.start.translate(0, -1), range.start);
    }
  }

  const diagnostic = new vscode.Diagnostic(
    range,
    item.message,
    item.severity === "warning"
      ? vscode.DiagnosticSeverity.Warning
      : vscode.DiagnosticSeverity.Error
  );
  diagnostic.source = "hydrangea";
  return diagnostic;
}

class Checker {
  constructor(output) {
    this.output = output;
    this.collection = vscode.languages.createDiagnosticCollection("hydrangea");
    this.running = new Map();
    this.warned = false;
  }

  async check(document) {
    if (document.languageId !== "hydrangea" || document.uri.scheme !== "file") {
      return;
    }

    // A newer check of the same file replaces the one in flight.
    const key = document.uri.toString();
    this.running.get(key)?.abort();
    const controller = new AbortController();
    this.running.set(key, controller);

    const { command, cwd } = await locateCompiler(document);
    const result = await execute(
      command,
      ["--check", "--json", document.uri.fsPath],
      { cwd, signal: controller.signal, timeout: CHECK_TIMEOUT_MS }
    );

    if (this.running.get(key) !== controller) {
      return;
    }
    this.running.delete(key);

    let items;
    try {
      items = JSON.parse(result.stdout);
    } catch {
      this.collection.delete(document.uri);
      this.fail(command, result);
      return;
    }

    this.collection.set(
      document.uri,
      items.map((item) => toDiagnostic(document, item))
    );
  }

  fail(command, { error, stdout, stderr }) {
    this.output.appendLine(`Could not check with ${command}`);
    this.output.appendLine([error?.message, stdout, stderr].filter(Boolean).join("\n"));
    if (!this.warned) {
      this.warned = true;
      vscode.window
        .showWarningMessage(
          "Hydrangea could not check this file. Build the compiler or set hydrangea.compilerPath.",
          "Show Output"
        )
        .then((choice) => choice && this.output.show());
    }
  }

  forget(document) {
    const key = document.uri.toString();
    this.running.get(key)?.abort();
    this.running.delete(key);
    this.collection.delete(document.uri);
  }

  dispose() {
    for (const controller of this.running.values()) {
      controller.abort();
    }
    this.collection.dispose();
  }
}

/** Run the file as a task, so its output appears in a terminal. */
async function runFile(document) {
  if (document.isUntitled) {
    vscode.window.showErrorMessage("Save the file before running it.");
    return;
  }
  await document.save();

  const config = vscode.workspace.getConfiguration("hydrangea", document.uri);
  const flags =
    config.get("run.mode") === "compile"
      ? config.get("run.compilerFlags")
      : ["--interp"];
  const { command, cwd } = await locateCompiler(document);

  const task = new vscode.Task(
    { type: "hydrangea", file: document.uri.fsPath },
    vscode.workspace.getWorkspaceFolder(document.uri) ?? vscode.TaskScope.Workspace,
    `run ${path.basename(document.uri.fsPath)}`,
    "hydrangea",
    new vscode.ProcessExecution(command, [...flags, document.uri.fsPath], { cwd })
  );
  task.presentationOptions = { clear: true, focus: false };
  return vscode.tasks.executeTask(task);
}

function activeDocument() {
  const document = vscode.window.activeTextEditor?.document;
  return document?.languageId === "hydrangea" ? document : undefined;
}

function registerCompilerFeatures(context) {
  const output = vscode.window.createOutputChannel("Hydrangea");
  const checker = new Checker(output);
  const checkAutomatically = (document) => {
    const config = vscode.workspace.getConfiguration("hydrangea", document.uri);
    if (config.get("check.onSave")) {
      checker.check(document);
    }
  };

  context.subscriptions.push(
    output,
    checker,
    vscode.commands.registerCommand("hydrangea.runFile", () => {
      const document = activeDocument();
      return document && runFile(document);
    }),
    vscode.commands.registerCommand("hydrangea.checkFile", async () => {
      const document = activeDocument();
      if (document) {
        await document.save();
        await checker.check(document);
      }
    }),
    vscode.workspace.onDidOpenTextDocument(checkAutomatically),
    vscode.workspace.onDidSaveTextDocument(checkAutomatically),
    vscode.workspace.onDidCloseTextDocument((document) => checker.forget(document))
  );

  vscode.workspace.textDocuments.forEach(checkAutomatically);
}

module.exports = {
  registerCompilerFeatures
};
