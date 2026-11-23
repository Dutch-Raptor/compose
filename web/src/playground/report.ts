// Keeps the compiler's own diagnostic report for the document in editor state.
//
// The language server's `compose/diagnosticReport` request renders diagnostics
// exactly as `compose check` prints them, as text segments tagged with style
// roles. This extension fetches the report after edits, turns every location
// in it into a document offset, and keeps those offsets mapped through later
// edits, so links in the output still land on the right code while the next
// report is on its way.

import { LSPPlugin, type LSPClientExtension } from "@codemirror/lsp-client";
import { MapMode, StateEffect, StateField, type ChangeDesc } from "@codemirror/state";
import { EditorView, ViewPlugin, type ViewUpdate } from "@codemirror/view";

/** An LSP position: zero-based line and UTF-16 character. */
interface Position {
  line: number;
  character: number;
}

/** The server's reply, before locations are resolved. */
interface WireReport {
  name: string;
  diagnostics: {
    severity: number;
    range: { start: Position; end: Position } | null;
    segments: [role: string | null, text: string][];
  }[];
}

/** A run of report text, optionally linking to a document offset or an explanation. */
export interface Part {
  text: string;
  /** The style role from the CLI renderer, such as `error` or `line-number`. */
  role: string | null;
  /** Where following the link goes, when the text names a place in this document. */
  target?: number;
  /** The diagnostic code the text names, when following it explains that code. */
  explain?: string;
}

export type Severity = "error" | "warning" | "note";

/** One diagnostic's rendered report. */
export interface Diagnostic {
  severity: Severity;
  /** The primary span in this document, or `null` when it lies elsewhere. */
  span: { from: number; to: number } | null;
  /** The header line: severity, code, and message. */
  head: Part[];
  /** Everything after the header: snippets, notes, and help. */
  body: Part[];
}

/** The latest report for the document. */
export interface Report {
  /** The document's name as the report spells it, such as `main.cmps`. */
  name: string;
  diagnostics: Diagnostic[];
}

const setReport = StateEffect.define<Report>();

/** Maps every offset in a report through a document change. */
function mapReport(report: Report, changes: ChangeDesc): Report {
  const part = (p: Part): Part =>
    p.target === undefined ? p : { ...p, target: changes.mapPos(p.target, -1) };
  return {
    name: report.name,
    diagnostics: report.diagnostics.map((d) => ({
      severity: d.severity,
      span: d.span && { from: changes.mapPos(d.span.from, -1), to: changes.mapPos(d.span.to, 1) },
      head: d.head.map(part),
      body: d.body.map(part),
    })),
  };
}

/** The latest report, or `null` before the first one arrives. */
export const reportField = StateField.define<Report | null>({
  create: () => null,
  update(value, tr) {
    for (const effect of tr.effects) if (effect.is(setReport)) return effect.value;
    return value && tr.docChanged ? mapReport(value, tr.changes) : value;
  },
});

/** Reports whether an update brought a new report, rather than only mapping the old one. */
export function reportReplaced(update: ViewUpdate) {
  return update.transactions.some((tr) => tr.effects.some((effect) => effect.is(setReport)));
}

const SEVERITIES: Record<number, Severity> = { 1: "error", 2: "warning" };

/** Matches the `name:line:column` locations the renderer writes. */
const LOCATION = /(\S+):(\d+):(\d+)/g;

/**
 * Matches the two places the renderer names a diagnostic code: the code in a
 * header's `error[E0004]`, and the `compose explain E0004` command in the hint
 * that ends a coded diagnostic. The code is the match's last five characters.
 */
const CODE = /(?<=\[)[EW]\d{4}(?=\])|compose explain [EW]\d{4}/g;

/** Splits the parts that name a diagnostic code so that the name links to its explanation. */
function linkCodes(parts: Part[]): Part[] {
  return parts.flatMap((part) => {
    if (part.target !== undefined) return [part];
    const split: Part[] = [];
    let last = 0;
    for (const match of part.text.matchAll(CODE)) {
      if (match.index > last) split.push({ text: part.text.slice(last, match.index), role: part.role });
      split.push({ text: match[0], role: part.role, explain: match[0].slice(-5) });
      last = match.index + match[0].length;
    }
    if (last < part.text.length) split.push({ text: part.text.slice(last), role: part.role });
    return split;
  });
}

/**
 * Resolves the wire report against the document. `resolve` turns an LSP
 * position into the current offset, or `null` when it no longer exists.
 */
function resolveReport(wire: WireReport, resolve: (position: Position) => number | null): Report {
  const place = (position: Position) => resolve(position) ?? undefined;
  return {
    name: wire.name,
    diagnostics: wire.diagnostics.map((diagnostic) => {
      const from = diagnostic.range && resolve(diagnostic.range.start);
      const to = diagnostic.range && resolve(diagnostic.range.end);
      const parts: Part[] = [];
      // Gutter line numbers link only inside snippets of this document.
      let inDocument = true;
      for (const [role, text] of diagnostic.segments) {
        if (role === "line-number" && inDocument && /^\s*\d+\s*$/.test(text)) {
          const padding = text.length - text.trimStart().length;
          if (padding) parts.push({ text: text.slice(0, padding), role });
          parts.push({
            text: text.trim(),
            role,
            target: place({ line: Number(text.trim()) - 1, character: 0 }),
          });
          continue;
        }
        let last = 0;
        for (const match of text.matchAll(LOCATION)) {
          inDocument = match[1] === wire.name;
          if (!inDocument) continue;
          if (match.index > last) parts.push({ text: text.slice(last, match.index), role });
          parts.push({
            text: match[0],
            role,
            target: place({ line: Number(match[2]) - 1, character: Number(match[3]) - 1 }),
          });
          last = match.index + match[0].length;
        }
        if (last < text.length) parts.push({ text: text.slice(last), role });
      }
      // The header is the first line; the rest is the body.
      const head: Part[] = [];
      let index = 0;
      for (; index < parts.length; index++) {
        const newline = parts[index].text.indexOf("\n");
        if (newline < 0) {
          head.push(parts[index]);
          continue;
        }
        const { text, role } = parts[index];
        if (newline > 0) head.push({ text: text.slice(0, newline), role });
        parts[index] = { text: text.slice(newline + 1), role };
        break;
      }
      return {
        severity: SEVERITIES[diagnostic.severity] ?? "note",
        span: from !== null && to !== null ? { from, to } : null,
        head: linkCodes(head),
        body: linkCodes(parts.slice(index).filter((part) => part.text)),
      };
    }),
  };
}

/** Requests a fresh report shortly after the document stops changing. */
const refresher = ViewPlugin.fromClass(
  class {
    private pending = -1;
    private generation = 0;

    constructor(readonly view: EditorView) {
      this.schedule(0);
    }

    update(update: ViewUpdate) {
      if (update.docChanged) this.schedule(300);
    }

    schedule(delay: number) {
      clearTimeout(this.pending);
      this.pending = window.setTimeout(() => void this.refresh(), delay);
    }

    async refresh() {
      const plugin = LSPPlugin.get(this.view);
      if (!plugin) return;
      try {
        await plugin.client.initializing;
        const generation = ++this.generation;
        plugin.client.sync();
        const uri = plugin.uri;
        await plugin.client.withMapping(async (mapping) => {
          const wire = await plugin.client.request<unknown, WireReport | null>(
            "compose/diagnosticReport",
            { textDocument: { uri } },
          );
          if (!wire || generation !== this.generation) return;
          const report = resolveReport(wire, (position) => {
            try {
              return mapping.mapPosition(uri, position, 1, MapMode.Simple);
            } catch {
              return null; // The position names a line the document no longer has.
            }
          });
          this.view.dispatch({ effects: setReport.of(report) });
        });
      } catch {
        // A restarting server leaves the previous report until the next edit.
      }
    }

    destroy() {
      clearTimeout(this.pending);
    }
  },
);

/** The compiler's rendered report for documents served by the language server. */
export function diagnosticReports(): LSPClientExtension {
  return { editorExtension: [reportField, refresher] };
}
