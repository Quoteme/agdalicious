// Replaces \-abbreviations with Unicode characters while typing in Agda
// files (see the agdalicious.unicode.* settings):
//   * typing a character that cannot continue the abbreviation replaces the
//     abbreviation before it at once (\to<space> -> → ),
//   * a complete abbreviation is replaced once typing pauses for `delay` ms
//     (\bZ -> ℤ, \to -> →), or, with a delay of 0, as soon as nothing longer
//     can start with it,
//   * moving the cursor away from a complete abbreviation replaces it.
import * as vscode from "vscode";
import { Abbreviations } from "./abbreviations";

const SECTION = "agdalicious.unicode";

export function isAgda(document: vscode.TextDocument): boolean {
  return document.languageId === "agda";
}

/** A complete abbreviation waiting to be replaced. */
interface Pending {
  document: vscode.TextDocument;
  // the leader and the abbreviation after it
  range: vscode.Range;
  text: string;
  symbol: string;
}

export class UnicodeInput implements vscode.Disposable {
  private enabled = true;
  private leader = "\\";
  private delay = 300;
  private abbreviations = new Abbreviations({});

  private pending: Pending | undefined;
  private timer: NodeJS.Timeout | undefined;
  // set while our own edit is applied, so that its events are ignored
  private applying = false;
  private readonly subscriptions: vscode.Disposable[] = [];

  constructor() {
    this.configure();
    this.subscriptions.push(
      vscode.workspace.onDidChangeConfiguration((e) => {
        if (e.affectsConfiguration(SECTION)) {
          this.configure();
        }
      }),
      vscode.workspace.onDidChangeTextDocument((e) => this.onChange(e)),
      vscode.window.onDidChangeTextEditorSelection((e) => this.onSelection(e)),
      vscode.window.onDidChangeActiveTextEditor(() => this.flush()),
    );
  }

  dispose(): void {
    this.clear();
    for (const s of this.subscriptions) {
      s.dispose();
    }
  }

  private configure(): void {
    const config = vscode.workspace.getConfiguration(SECTION);
    this.enabled = config.get<boolean>("enabled", true);
    this.leader = config.get<string>("leader", "\\") || "\\";
    this.delay = Math.max(0, config.get<number>("delay", 300));
    // object settings are merged: the defaults plus the user's entries
    this.abbreviations = new Abbreviations(config.get<Record<string, string | null>>("abbreviations", {}));
    this.clear();
  }

  private clear(): void {
    if (this.timer !== undefined) {
      clearTimeout(this.timer);
      this.timer = undefined;
    }
    this.pending = undefined;
  }

  private onChange(e: vscode.TextDocumentChangeEvent): void {
    if (this.applying || e.contentChanges.length === 0) {
      return;
    }
    if (!this.enabled || !isAgda(e.document)) {
      this.clear();
      return;
    }
    const editor = vscode.window.activeTextEditor;
    // only plain typing at a single cursor
    if (editor?.document !== e.document || e.contentChanges.length !== 1) {
      this.clear();
      return;
    }
    const change = e.contentChanges[0];
    this.clear();
    if (change.text === "" || change.text.includes("\n")) {
      return;
    }
    const cursor = e.document.positionAt(change.rangeOffset + change.text.length);
    const line = e.document.lineAt(cursor.line).text.slice(0, cursor.character);
    const start = line.lastIndexOf(this.leader);
    if (start < 0) {
      return;
    }
    const typed = line.slice(start + this.leader.length);
    const action = this.abbreviations.decide(typed);
    if (action.kind === "none") {
      return;
    }
    const pending: Pending = {
      document: e.document,
      range: new vscode.Range(cursor.line, start, cursor.line, start + this.leader.length + action.abbrev.length),
      text: this.leader + action.abbrev,
      symbol: action.symbol,
    };
    if (action.kind === "now" || (action.final && this.delay === 0)) {
      void this.replace(editor, pending);
      return;
    }
    this.pending = pending;
    if (this.delay > 0) {
      this.timer = setTimeout(() => {
        this.timer = undefined;
        this.flush();
      }, this.delay);
    }
  }

  // the cursor left a complete abbreviation: replace it
  private onSelection(e: vscode.TextEditorSelectionChangeEvent): void {
    if (this.applying || this.pending === undefined || e.textEditor.document !== this.pending.document) {
      return;
    }
    const cursor = e.selections[0];
    if (e.selections.length !== 1 || !cursor.isEmpty || !cursor.active.isEqual(this.pending.range.end)) {
      this.flush();
    }
  }

  /** Replace the pending abbreviation, if it is still there. */
  private flush(): void {
    const pending = this.pending;
    this.clear();
    if (pending === undefined) {
      return;
    }
    const editor = vscode.window.visibleTextEditors.find((ed) => ed.document === pending.document);
    if (editor !== undefined) {
      void this.replace(editor, pending);
    }
  }

  private async replace(editor: vscode.TextEditor, pending: Pending): Promise<void> {
    if (editor.document.getText(pending.range) !== pending.text) {
      return;
    }
    this.applying = true;
    try {
      await editor.edit((b) => b.replace(pending.range, pending.symbol), {
        undoStopBefore: false,
        undoStopAfter: false,
      });
    } finally {
      this.applying = false;
    }
  }
}
