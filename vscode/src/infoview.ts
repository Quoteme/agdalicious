// The infoview: a read-only document beside the editor showing what the
// server reports (agda/infoview) for the cursor position in the most recently
// focused Agda editor. Keep in sync with nvim/lua/agdalicious/infoview.lua.
import * as vscode from "vscode";
import type { Lsp } from "./lsp";
import { isAgda } from "./unicode";

// keep in sync with server/src/Agdalicious/Infoview.hs
const METHOD = "agda/infoview";
const URI = vscode.Uri.parse("agdalicious-infoview:Agda%20infoview");

interface InfoviewResult {
  goals?: { name: string; goalType: string; context?: string[] }[];
  messages?: string[];
}

function format(result: InfoviewResult): string {
  const lines: string[] = [];
  for (const goal of result.goals ?? []) {
    lines.push(...(goal.context ?? []), "─".repeat(20), `${goal.name} : ${goal.goalType}`, "");
  }
  for (const msg of result.messages ?? []) {
    lines.push(...msg.split("\n"));
  }
  return lines.length === 0 ? "No goals." : lines.join("\n");
}

export class Infoview implements vscode.Disposable, vscode.TextDocumentContentProvider {
  private text = "";
  private timer: NodeJS.Timeout | undefined;
  // the latest request, so that an older reply does not overwrite a newer one
  private generation = 0;
  private readonly changed = new vscode.EventEmitter<vscode.Uri>();
  readonly onDidChange = this.changed.event;
  private readonly subscriptions: vscode.Disposable[] = [this.changed];

  constructor(private readonly lsp: Lsp) {
    this.subscriptions.push(
      vscode.workspace.registerTextDocumentContentProvider(URI.scheme, this),
      vscode.window.onDidChangeTextEditorSelection((e) => this.schedule(e.textEditor)),
      vscode.window.onDidChangeActiveTextEditor((e) => e && this.schedule(e)),
      // a check finished: what the server knows about the goals changed
      vscode.languages.onDidChangeDiagnostics(() => {
        const editor = vscode.window.activeTextEditor;
        if (editor) {
          this.schedule(editor);
        }
      }),
    );
  }

  provideTextDocumentContent(): string {
    return this.text;
  }

  private isOpen(): boolean {
    return vscode.window.visibleTextEditors.some((e) => e.document.uri.toString() === URI.toString());
  }

  async toggle(): Promise<void> {
    if (this.isOpen()) {
      await this.close();
    } else {
      await this.open();
    }
  }

  async open(): Promise<void> {
    const source = vscode.window.activeTextEditor;
    const doc = await vscode.workspace.openTextDocument(URI);
    await vscode.window.showTextDocument(doc, { viewColumn: vscode.ViewColumn.Beside, preserveFocus: true, preview: false });
    if (source) {
      void this.update(source);
    }
  }

  async close(): Promise<void> {
    for (const group of vscode.window.tabGroups.all) {
      for (const tab of group.tabs) {
        if (tab.input instanceof vscode.TabInputText && tab.input.uri.toString() === URI.toString()) {
          await vscode.window.tabGroups.close(tab);
        }
      }
    }
  }

  private schedule(editor: vscode.TextEditor): void {
    if (!isAgda(editor.document) || editor.document.uri.scheme !== "file" || !this.isOpen()) {
      return;
    }
    if (this.timer !== undefined) {
      clearTimeout(this.timer);
    }
    this.timer = setTimeout(() => {
      this.timer = undefined;
      void this.update(editor);
    }, 100);
  }

  private async update(editor: vscode.TextEditor): Promise<void> {
    if (!isAgda(editor.document)) {
      return;
    }
    const generation = ++this.generation;
    const client = this.lsp.running;
    let text: string;
    if (client === undefined) {
      text = "agdalicious-lsp is not running.";
    } else {
      try {
        const result = await client.sendRequest<InfoviewResult | null>(METHOD, {
          textDocument: { uri: client.code2ProtocolConverter.asUri(editor.document.uri) },
          position: client.code2ProtocolConverter.asPosition(editor.selection.active),
        });
        if (result === null) {
          return;
        }
        text = format(result);
      } catch (err) {
        text = `error: ${err instanceof Error ? err.message : String(err)}`;
      }
    }
    if (generation === this.generation && text !== this.text) {
      this.text = text;
      this.changed.fire(URI);
    }
  }

  dispose(): void {
    if (this.timer !== undefined) {
      clearTimeout(this.timer);
    }
    for (const s of this.subscriptions) {
      s.dispose();
    }
  }
}
