import * as vscode from "vscode";
import { UnicodeInput } from "./unicode";

export function activate(context: vscode.ExtensionContext): void {
  context.subscriptions.push(new UnicodeInput());
}

export function deactivate(): void {}
