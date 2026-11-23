// Renaming that first asks the server whether the cursor is on a renameable name.

import { LSPPlugin, renameSymbol } from "@codemirror/lsp-client";
import type { Command } from "@codemirror/view";

/** Opens the rename prompt only where `textDocument/prepareRename` allows it. */
export const rename: Command = (view) => {
  const plugin = LSPPlugin.get(view);
  if (!plugin) return false;
  plugin.client.sync();
  plugin.client
    .request<unknown, unknown>("textDocument/prepareRename", {
      textDocument: { uri: plugin.uri },
      position: plugin.toPosition(view.state.selection.main.head),
    })
    .then(
      (answer) => {
        if (answer) renameSymbol(view);
        else plugin.reportError("Rename", "nothing to rename here");
      },
      (error) => plugin.reportError("Rename failed", error),
    );
  return true;
};
