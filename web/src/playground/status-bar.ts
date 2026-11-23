// Fills the playground's status bar with problem counts and the cursor position.

import { ViewPlugin, type ViewUpdate } from "@codemirror/view";
import { countProblems, describeCounts } from "./output";
import { reportField } from "./report";

/** The status bar fields this plugin owns. */
export interface StatusElements {
  /** Receives "N errors, M warnings". */
  counts: HTMLElement;
  /** Receives "Ln L, Col C". */
  cursor: HTMLElement;
}

/** Keeps the status bar's counts and cursor position current. */
export function statusBar(elements: StatusElements) {
  return ViewPlugin.define((view) => {
    const render = () => {
      const report = view.state.field(reportField);
      elements.counts.textContent = report ? describeCounts(countProblems(report)) : "";
      const head = view.state.selection.main.head;
      const line = view.state.doc.lineAt(head);
      elements.cursor.textContent = `Ln ${line.number}, Col ${head - line.from + 1}`;
    };
    render();
    return {
      update(update: ViewUpdate) {
        if (update.docChanged || update.selectionSet || update.transactions.some((tr) => tr.effects.length)) {
          render();
        }
      },
    };
  });
}
