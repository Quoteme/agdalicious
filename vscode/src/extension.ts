import * as vscode from "vscode";

export function activate(context: vscode.ExtensionContext): void {
  context.subscriptions.push(
    vscode.commands.registerCommand("agdalicious.hello", () => {
      vscode.window.showInformationMessage("Hello from agdalicious!");
    }),
  );
}

export function deactivate(): void {}
