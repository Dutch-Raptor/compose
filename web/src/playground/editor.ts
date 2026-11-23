// The playground editor: CodeMirror connected to the in-browser language server.

import { autocompletion, closeBrackets, closeBracketsKeymap, completionKeymap } from "@codemirror/autocomplete";
import { defaultKeymap, history, historyKeymap, indentWithTab } from "@codemirror/commands";
import { bracketMatching, indentOnInput, indentUnit } from "@codemirror/language";
import { lintGutter, lintKeymap } from "@codemirror/lint";
import {
  LSPClient,
  findReferencesKeymap,
  formatDocument,
  formatKeymap,
  hoverTooltips,
  jumpToDefinitionKeymap,
  serverCompletion,
  serverDiagnostics,
  signatureHelp,
} from "@codemirror/lsp-client";
import { highlightSelectionMatches, searchKeymap } from "@codemirror/search";
import { Compartment, EditorState, type Extension } from "@codemirror/state";
import {
  EditorView,
  crosshairCursor,
  drawSelection,
  dropCursor,
  highlightActiveLine,
  highlightActiveLineGutter,
  highlightSpecialChars,
  keymap,
  lineNumbers,
  rectangularSelection,
} from "@codemirror/view";
import { Vim, vim } from "@replit/codemirror-vim";
import { quickFix } from "./code-actions";
import { type OutputElements, compilerOutput } from "./output";
import { rename } from "./rename";
import { diagnosticReports } from "./report";
import { semanticTokens } from "./semantic-tokens";
import { type StatusElements, statusBar } from "./status-bar";
import { connectWorker } from "./transport";

/** The URI the single playground document is opened under. */
export const DOCUMENT_URI = "untitled:main.cmps";

/** Options the page controls after the editor is created. */
export interface Playground {
  view: EditorView;
  /** Replaces the whole program, as when opening an example. */
  setSource(source: string): void;
  /** Turns Vim key bindings on or off. */
  setVim(enabled: boolean): void;
  /** Formats the program with the language server. */
  format(): void;
}

/** Editor key bindings that are not part of a plugin's own keymap. */
const playgroundKeymap = keymap.of([
  { key: "F2", run: rename, preventDefault: true },
  { key: "Mod-.", run: quickFix, preventDefault: true },
  ...formatKeymap,
  ...jumpToDefinitionKeymap,
  ...findReferencesKeymap,
]);

/** Ex commands available in Vim mode, defined once per page. */
function defineExCommands() {
  type VimAdapter = { cm6: EditorView };
  Vim.defineEx("fmt", "fmt", (cm: VimAdapter) => formatDocument(cm.cm6));
  Vim.defineEx("rename", "ren", (cm: VimAdapter) => rename(cm.cm6));
  Vim.defineEx("fix", "fix", (cm: VimAdapter) => quickFix(cm.cm6));
}

/** Creates the playground editor in `parent`. */
export function createPlayground(options: {
  parent: HTMLElement;
  source: string;
  vim: boolean;
  onStatus: (status: string) => void;
  /** Where to show the compiler's rendered report. */
  output: OutputElements;
  /** Where to show problem counts and the cursor position. */
  status: StatusElements;
}): Playground {
  defineExCommands();
  const client = new LSPClient({
    timeout: 15000,
    extensions: [
      serverCompletion(),
      hoverTooltips(),
      signatureHelp(),
      serverDiagnostics(),
      semanticTokens(),
      diagnosticReports(),
    ],
  });
  options.onStatus("Loading the language server…");
  connectWorker(client, (error) => {
    console.error("The language server stopped and was restarted:", error);
    options.onStatus("The language server restarted after an internal error.");
  });
  client.initializing.then(
    () => options.onStatus("Ready"),
    (error: unknown) => options.onStatus(`The language server failed to start: ${String(error)}`),
  );

  const vimMode = new Compartment();
  const extensions: Extension[] = [
    vimMode.of(options.vim ? vim() : []),
    lineNumbers(),
    highlightActiveLineGutter(),
    highlightSpecialChars(),
    history(),
    drawSelection(),
    dropCursor(),
    EditorState.allowMultipleSelections.of(true),
    indentOnInput(),
    indentUnit.of("    "),
    bracketMatching(),
    closeBrackets(),
    autocompletion(),
    rectangularSelection(),
    crosshairCursor(),
    highlightActiveLine(),
    highlightSelectionMatches(),
    lintGutter(),
    playgroundKeymap,
    keymap.of([
      ...closeBracketsKeymap,
      ...defaultKeymap,
      ...searchKeymap,
      ...historyKeymap,
      ...completionKeymap,
      ...lintKeymap,
      indentWithTab,
    ]),
    // The editable content is already in the tab order; the explicit tabindex
    // lets checkers see that the scrolling region around it is keyboard-reachable.
    EditorView.contentAttributes.of({ "aria-label": "Compose program", tabindex: "0" }),
    client.plugin(DOCUMENT_URI, "compose"),
    compilerOutput(options.output),
    statusBar(options.status),
  ];

  const view = new EditorView({
    parent: options.parent,
    state: EditorState.create({ doc: options.source, extensions }),
  });

  return {
    view,
    setSource(source) {
      view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: source } });
    },
    setVim(enabled) {
      view.dispatch({ effects: vimMode.reconfigure(enabled ? vim() : []) });
    },
    format() {
      formatDocument(view);
    },
  };
}
