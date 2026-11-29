import * as vscode from "vscode";
import { Infoview } from "./infoview";
import { Lsp } from "./lsp";
import { isAgda, UnicodeInput } from "./unicode";

export async function activate(context: vscode.ExtensionContext): Promise<void> {
  const lsp = new Lsp(context.extensionPath);
  const infoview = new Infoview(lsp);
  context.subscriptions.push(lsp, infoview, new UnicodeInput());

  // Evaluate the selection, or an expression asked for, in the scope of the
  // current Agda file.
  const evaluate = (mode: string) => () => {
    const editor = vscode.window.activeTextEditor;
    if (editor === undefined || !isAgda(editor.document)) {
      void vscode.window.showWarningMessage("agdalicious: not in an Agda file");
      return;
    }
    const selected = editor.selections
      .map((s) => editor.document.getText(s))
      .join(" ")
      .trim();
    return lsp.evaluate(editor.document, mode, selected === "" ? undefined : selected);
  };

  context.subscriptions.push(
    // :AgdaCompute, :AgdaCompute! and the server's other ComputeModes
    vscode.commands.registerCommand("agdalicious.computeNormal", evaluate("DefaultCompute")),
    vscode.commands.registerCommand("agdalicious.computeHead", evaluate("HeadCompute")),
    vscode.commands.registerCommand("agdalicious.computeIgnoreAbstract", evaluate("IgnoreAbstract")),
    vscode.commands.registerCommand("agdalicious.computeShow", evaluate("UseShowInstance")),
    // :AgdaRestart
    vscode.commands.registerCommand("agdalicious.restart", () => lsp.restart()),
    // :AgdaInfo [toggle|open|close]
    vscode.commands.registerCommand("agdalicious.info.toggle", () => infoview.toggle()),
    vscode.commands.registerCommand("agdalicious.info.open", () => infoview.open()),
    vscode.commands.registerCommand("agdalicious.info.close", () => infoview.close()),
  );

  await lsp.start();
}

export function deactivate(): void {}
