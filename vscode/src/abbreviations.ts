// The \-abbreviation table and the decision of what to do with what has been
// typed after the leader, in the spirit of Agda's emacs input method (and of
// the neovim plugin's unicode.lua). Kept free of the vscode API so it can be
// tested on its own.

export type Action =
  // nothing to replace (yet)
  | { kind: "none" }
  // replace leader + `abbrev` (a prefix of what was typed) with `symbol` now
  | { kind: "now"; abbrev: string; symbol: string }
  // `typed` is a complete abbreviation; replace it with `symbol` once typing
  // pauses. `final` means no longer abbreviation starts with it.
  | { kind: "later"; abbrev: string; symbol: string; final: boolean };

export class Abbreviations {
  private readonly table: Map<string, string>;
  // every proper prefix of every key: "is something longer still possible?"
  private readonly prefixes = new Set<string>();

  constructor(entries: Record<string, string | null | undefined>) {
    this.table = new Map();
    for (const [key, symbol] of Object.entries(entries)) {
      if (key !== "" && typeof symbol === "string") {
        this.table.set(key, symbol);
      }
    }
    for (const key of this.table.keys()) {
      for (let i = 1; i < key.length; i++) {
        this.prefixes.add(key.slice(0, i));
      }
    }
  }

  lookup(abbrev: string): string | undefined {
    return this.table.get(abbrev);
  }

  /** What to do now that `typed` follows the leader. */
  decide(typed: string): Action {
    if (typed === "") {
      return { kind: "none" };
    }
    const symbol = this.table.get(typed);
    const longer = this.prefixes.has(typed);
    if (symbol !== undefined) {
      return { kind: "later", abbrev: typed, symbol, final: !longer };
    }
    if (longer) {
      return { kind: "none" };
    }
    // the last character ended the abbreviation; replace what came before it
    const chars = Array.from(typed);
    const abbrev = chars.slice(0, -1).join("");
    const before = this.table.get(abbrev);
    return before !== undefined ? { kind: "now", abbrev, symbol: before } : { kind: "none" };
  }
}
