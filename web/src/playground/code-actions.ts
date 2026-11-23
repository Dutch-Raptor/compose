// Quick fixes from `textDocument/codeAction`, offered in a small menu.

import { LSPPlugin } from "@codemirror/lsp-client";
import type { Command, EditorView } from "@codemirror/view";

interface Position {
  line: number;
  character: number;
}

interface TextEdit {
  range: { start: Position; end: Position };
  newText: string;
}

interface CodeAction {
  title: string;
  edit?: {
    changes?: Record<string, TextEdit[]>;
    documentChanges?: { textDocument: { uri: string }; edits: TextEdit[] }[];
  };
}

/** Applies the edits an action makes to this editor's document. */
function apply(view: EditorView, plugin: LSPPlugin, action: CodeAction) {
  const edits = [
    ...(action.edit?.changes?.[plugin.uri] ?? []),
    ...(action.edit?.documentChanges ?? [])
      .filter((change) => change.textDocument.uri === plugin.uri)
      .flatMap((change) => change.edits),
  ];
  const doc = plugin.syncedDoc;
  view.dispatch({
    changes: edits.map((edit) => ({
      from: plugin.unsyncedChanges.mapPos(plugin.fromPosition(edit.range.start, doc), 1),
      to: plugin.unsyncedChanges.mapPos(plugin.fromPosition(edit.range.end, doc), -1),
      insert: edit.newText,
    })),
    userEvent: "quickfix",
  });
}

/** Shows `actions` as a keyboard-navigable menu at the cursor. */
function showMenu(view: EditorView, plugin: LSPPlugin, actions: CodeAction[]) {
  const coords = view.coordsAtPos(view.state.selection.main.head);
  const menu = document.createElement("ul");
  menu.className = "quick-fix-menu";
  menu.setAttribute("role", "menu");
  menu.setAttribute("aria-label", "Quick fixes");
  const close = () => {
    menu.remove();
    view.focus();
  };
  for (const action of actions) {
    const item = document.createElement("li");
    item.setAttribute("role", "none");
    const button = document.createElement("button");
    button.type = "button";
    button.setAttribute("role", "menuitem");
    button.textContent = action.title;
    button.addEventListener("click", () => {
      close();
      apply(view, plugin, action);
    });
    item.append(button);
    menu.append(item);
  }
  menu.addEventListener("keydown", (event) => {
    const buttons = [...menu.querySelectorAll("button")];
    const index = buttons.indexOf(document.activeElement as HTMLButtonElement);
    if (event.key === "Escape") close();
    else if (event.key === "ArrowDown") buttons[(index + 1) % buttons.length]?.focus();
    else if (event.key === "ArrowUp")
      buttons[(index - 1 + buttons.length) % buttons.length]?.focus();
    else return;
    event.preventDefault();
  });
  menu.addEventListener("focusout", (event) => {
    if (!menu.contains(event.relatedTarget as Node | null)) menu.remove();
  });
  menu.style.left = `${coords?.left ?? 0}px`;
  menu.style.top = `${coords?.bottom ?? 0}px`;
  document.body.append(menu);
  menu.querySelector("button")?.focus();
}

/** Requests quick fixes for the selection and offers them. */
export const quickFix: Command = (view) => {
  const plugin = LSPPlugin.get(view);
  if (!plugin) return false;
  plugin.client.sync();
  const { from, to } = view.state.selection.main;
  plugin.client
    .request<unknown, CodeAction[] | null>("textDocument/codeAction", {
      textDocument: { uri: plugin.uri },
      range: { start: plugin.toPosition(from), end: plugin.toPosition(to) },
      context: { diagnostics: [], only: ["quickfix"] },
    })
    .then(
      (actions) => {
        if (!actions?.length) plugin.reportError("Quick fix", "no fixes available here");
        else if (actions.length === 1) apply(view, plugin, actions[0]);
        else showMenu(view, plugin, actions);
      },
      (error) => plugin.reportError("Quick fix failed", error),
    );
  return true;
};
