// Shows the compiler's report in the playground's terminal pane, as
// `compose check` would print it, with every location linking into the editor.

import { EditorView, ViewPlugin, type ViewUpdate } from "@codemirror/view";
import { type Part, type Report, reportField, reportReplaced } from "./report";

/** The terminal pane's parts, owned by the page. */
export interface OutputElements {
  /** The command line shown above the report. */
  prompt: HTMLElement;
  /** Receives one article per diagnostic. */
  report: HTMLElement;
  /** The closing summary line. */
  summary: HTMLElement;
}

const plural = (count: number, word: string) => `${count} ${word}${count === 1 ? "" : "s"}`;

/** Counts a report's errors and warnings. */
export function countProblems(report: Report) {
  const errors = report.diagnostics.filter((d) => d.severity === "error").length;
  const warnings = report.diagnostics.filter((d) => d.severity === "warning").length;
  return { errors, warnings };
}

/** Describes the counts the way the status bar and summary phrase them. */
export function describeCounts({ errors, warnings }: { errors: number; warnings: number }) {
  return `${plural(errors, "error")}, ${plural(warnings, "warning")}`;
}

/** Moves the editor selection to `from`–`to` and focuses the editor. */
function jump(view: EditorView, from: number, to = from) {
  const length = view.state.doc.length;
  view.dispatch({
    selection: { anchor: Math.min(from, length), head: Math.min(to, length) },
    scrollIntoView: true,
  });
  view.focus();
}

/** Renders report parts as spans, linking parts that name a place. */
function renderParts(parts: Part[], follow: (index: number) => void): Node[] {
  return parts.map((part, index) => {
    const span = document.createElement("span");
    if (part.role) span.className = `out-${part.role}`;
    if (part.target === undefined) {
      span.textContent = part.text;
      return span;
    }
    const link = document.createElement("a");
    link.href = "#";
    link.className = "out-link";
    link.textContent = part.text;
    link.addEventListener("click", (event) => {
      event.preventDefault();
      follow(index);
    });
    span.append(link);
    return span;
  });
}

class OutputView {
  /** Each diagnostic's article, in report order. */
  private articles: HTMLElement[] = [];

  constructor(
    readonly view: EditorView,
    readonly elements: OutputElements,
  ) {
    this.render();
  }

  update(update: ViewUpdate) {
    if (reportReplaced(update)) this.render();
    else if (update.selectionSet || update.docChanged) this.markCurrent();
  }

  /** Looks up a diagnostic in the current, edit-mapped report. */
  private current(index: number) {
    return this.view.state.field(reportField)?.diagnostics[index];
  }

  private render() {
    const report = this.view.state.field(reportField);
    const { prompt, report: container, summary } = this.elements;
    if (!report) {
      container.replaceChildren();
      summary.textContent = "";
      return;
    }
    prompt.textContent = `$ compose check ${report.name}`;
    this.articles = report.diagnostics.map((diagnostic, index) => {
      const article = document.createElement("article");
      article.className = `out-diagnostic out-${diagnostic.severity}-diagnostic`;

      const head = document.createElement("a");
      head.href = "#";
      head.className = "out-head";
      // The whole header is one link to the primary span.
      head.append(
        ...diagnostic.head.map(({ text, role }) => {
          const span = document.createElement("span");
          if (role) span.className = `out-${role}`;
          span.textContent = text;
          return span;
        }),
      );
      head.addEventListener("click", (event) => {
        event.preventDefault();
        const span = this.current(index)?.span;
        if (span) jump(this.view, span.from, span.to);
      });

      const body = document.createElement("pre");
      body.className = "out-body";
      body.append(
        ...renderParts(diagnostic.body, (part) => {
          const target = this.current(index)?.body[part]?.target;
          if (target !== undefined) jump(this.view, target);
        }),
      );
      article.append(head, body);
      return article;
    });
    container.replaceChildren(...this.articles);

    const counts = countProblems(report);
    if (counts.errors) {
      summary.textContent = `error: could not check ${report.name} due to ${plural(counts.errors, "previous error")}${counts.warnings ? `; ${plural(counts.warnings, "warning")} emitted` : ""}`;
    } else if (counts.warnings) {
      summary.textContent = `warning: ${report.name} checks with ${plural(counts.warnings, "warning")}`;
    } else {
      summary.textContent = `✓ ${report.name} checks`;
    }
    summary.dataset.state = counts.errors ? "error" : counts.warnings ? "warning" : "ok";
    this.markCurrent();
  }

  /** Highlights the diagnostics whose primary span contains the cursor. */
  private markCurrent() {
    const head = this.view.state.selection.main.head;
    const diagnostics = this.view.state.field(reportField)?.diagnostics ?? [];
    this.articles.forEach((article, index) => {
      const span = diagnostics[index]?.span;
      article.classList.toggle("out-current", !!span && span.from <= head && head <= span.to);
    });
  }
}

/** Renders the compiler output for the editor's document into `elements`. */
export function compilerOutput(elements: OutputElements) {
  return ViewPlugin.define((view) => new OutputView(view, elements));
}
