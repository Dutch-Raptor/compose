// Colors the document with the server's semantic tokens.
//
// Token classes match `compose highlight` (`hl-keyword`, `hl-function`, ...),
// so the playground and rendered code blocks share one stylesheet.

import { LSPPlugin, type LSPClientExtension } from "@codemirror/lsp-client";
import { MapMode, RangeSetBuilder, StateEffect, StateField } from "@codemirror/state";
import {
  Decoration,
  type DecorationSet,
  EditorView,
  ViewPlugin,
  type ViewUpdate,
} from "@codemirror/view";

/** The relative encoding of `textDocument/semanticTokens/full`. */
interface SemanticTokens {
  data: number[];
}

const setTokens = StateEffect.define<DecorationSet>();

/** The current token decorations, mapped through edits until replaced. */
const tokenField = StateField.define<DecorationSet>({
  create: () => Decoration.none,
  update(value, tr) {
    for (const effect of tr.effects) if (effect.is(setTokens)) return effect.value;
    return tr.docChanged ? value.map(tr.changes) : value;
  },
  provide: (field) => EditorView.decorations.from(field),
});

/** Converts an LSP token type name to the shared CSS class suffix. */
function className(type: string, modifiers: string[]): string {
  if (type === "comment" && modifiers.includes("documentation")) return "doc-comment";
  return type.replace(/[A-Z]/g, (letter) => `-${letter.toLowerCase()}`);
}

/** Builds decorations for encoded tokens, placing each through `map`. */
function decorations(
  plugin: LSPPlugin,
  tokens: SemanticTokens,
  map: (line: number, character: number) => number | null,
): DecorationSet {
  const legend = plugin.client.serverCapabilities?.semanticTokensProvider?.legend;
  if (!legend) return Decoration.none;
  const marks = new Map<string, Decoration>();
  const builder = new RangeSetBuilder<Decoration>();
  const { data } = tokens;
  let line = 0;
  let character = 0;
  for (let i = 0; i + 4 < data.length; i += 5) {
    line += data[i];
    character = data[i] === 0 ? character + data[i + 1] : data[i + 1];
    const from = map(line, character);
    const to = map(line, character + data[i + 2]);
    if (from === null || to === null || to <= from) continue;
    const modifiers = legend.tokenModifiers.filter((_, bit) => data[i + 4] & (1 << bit));
    const name = className(legend.tokenTypes[data[i + 3]] ?? "variable", modifiers);
    const declaration = modifiers.includes("declaration");
    const key = declaration ? `${name}*` : name;
    let mark = marks.get(key);
    if (!mark) {
      mark = Decoration.mark({ class: `hl-${name}${declaration ? " hl-declaration" : ""}` });
      marks.set(key, mark);
    }
    builder.add(from, to, mark);
  }
  return builder.finish();
}

/** Requests fresh tokens shortly after the document stops changing. */
const refresher = ViewPlugin.fromClass(
  class {
    private pending = -1;
    private generation = 0;

    constructor(readonly view: EditorView) {
      this.schedule(0);
    }

    update(update: ViewUpdate) {
      if (update.docChanged) this.schedule(250);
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
          const tokens = await plugin.client.request<unknown, SemanticTokens | null>(
            "textDocument/semanticTokens/full",
            { textDocument: { uri } },
          );
          if (!tokens || generation !== this.generation) return;
          const set = decorations(plugin, tokens, (line, character) =>
            mapping.mapPosition(uri, { line, character }, 1, MapMode.Simple),
          );
          this.view.dispatch({ effects: setTokens.of(set) });
        });
      } catch {
        // A restarting server leaves the previous colors until the next edit.
      }
    }

    destroy() {
      clearTimeout(this.pending);
    }
  },
);

/** Semantic highlighting for documents served by the language server. */
export function semanticTokens(): LSPClientExtension {
  return {
    clientCapabilities: {
      textDocument: {
        semanticTokens: {
          requests: { full: true },
          tokenTypes: [],
          tokenModifiers: ["declaration", "documentation"],
          formats: ["relative"],
        },
      },
    },
    editorExtension: [tokenField, refresher],
  };
}
