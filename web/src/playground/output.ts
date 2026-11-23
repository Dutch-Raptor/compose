// Shows the compiler's report in the playground's terminal pane, as
// `compose check` would print it, with every location linking into the editor
// and every diagnostic code linking to what `compose explain` prints for it.

import { EditorView, ViewPlugin, type ViewUpdate } from "@codemirror/view";
import { loadExplanation } from "./explanations";
import { type Part, type Report, reportField, reportReplaced } from "./report";

/** The terminal pane's parts, owned by the page. */
export interface OutputElements {
  /** The command line shown above the report. */
  prompt: HTMLElement;
  /** Receives one article per diagnostic. */
  report: HTMLElement;
  /** The closing summary line. */
  summary: HTMLElement;
  /** Receives an explanation in place of the report and summary; focusable, as it scrolls. */
  explanation: HTMLElement;
  /** Returns from an explanation to the report; shown only while explaining. */
  back: HTMLButtonElement;
}

/** The heading level explanations start at, under the pane's own `h2`. */
const EXPLANATION_LEVEL = 3;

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

/** Creates a link that runs `action` instead of navigating. */
function actionLink(text: string, className: string, action: (link: HTMLAnchorElement) => void) {
  const link = document.createElement("a");
  link.href = "#";
  link.className = className;
  link.textContent = text;
  link.addEventListener("click", (event) => {
    event.preventDefault();
    action(link);
  });
  return link;
}

/** Creates a paragraph of plain text. */
function paragraph(text: string) {
  const element = document.createElement("p");
  element.textContent = text;
  return element;
}

/** What following the links in report text does. */
interface Follow {
  /** Follows the link of the part at `index`, which names a place. */
  place(index: number): void;
  /** Opens the explanation of `code`; `link` is the link that asked. */
  explain(code: string, link: HTMLAnchorElement): void;
}

/** Renders one report part as a span, linking it when it names a place or a code. */
function renderPart(part: Part, index: number, follow: Follow): HTMLElement {
  const span = document.createElement("span");
  if (part.role) span.className = `out-${part.role}`;
  if (part.explain !== undefined) {
    const code = part.explain;
    const link = actionLink(part.text, "out-link", (link) => follow.explain(code, link));
    // A bare code reads better with its purpose; the name still contains the visible code.
    if (part.text === code) link.setAttribute("aria-label", `Explain ${code}`);
    span.append(link);
  } else if (part.target !== undefined) {
    span.append(actionLink(part.text, "out-link", () => follow.place(index)));
  } else {
    span.textContent = part.text;
  }
  return span;
}

class OutputView {
  /** Each diagnostic's article, in report order. */
  private articles: HTMLElement[] = [];
  /** The link that opened the explanation, while one is shown or loading. */
  private opener: HTMLAnchorElement | null = null;

  constructor(
    readonly view: EditorView,
    readonly elements: OutputElements,
  ) {
    elements.back.addEventListener("click", () => this.closeExplanation());
    elements.explanation.addEventListener("keydown", (event) => {
      if (event.key === "Escape") this.closeExplanation();
    });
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
    if (!this.opener) prompt.textContent = `$ compose check ${report.name}`;
    const explain = (code: string, link: HTMLAnchorElement) => void this.openExplanation(code, link);
    this.articles = report.diagnostics.map((diagnostic, index) => {
      const article = document.createElement("article");
      article.className = `out-diagnostic out-${diagnostic.severity}-diagnostic`;

      // The message links to the primary span; a code links to its explanation.
      const head = document.createElement("div");
      head.className = "out-head";
      const message = actionLink("", "out-head-link", () => {
        const span = this.current(index)?.span;
        if (span) jump(this.view, span.from, span.to);
      });
      diagnostic.head.forEach((part, at) => {
        const rendered = renderPart(part, at, { place: () => {}, explain });
        if (part.role === "message") message.append(rendered);
        else head.append(rendered);
      });
      head.append(message);

      const body = document.createElement("pre");
      body.className = "out-body";
      body.append(
        ...diagnostic.body.map((part, at) =>
          renderPart(part, at, {
            place: (part) => {
              const target = this.current(index)?.body[part]?.target;
              if (target !== undefined) jump(this.view, target);
            },
            explain,
          }),
        ),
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

  /** Shows `code`'s explanation in place of the report, as `compose explain` would print it. */
  private async openExplanation(code: string, link: HTMLAnchorElement) {
    const { prompt, report, summary, explanation, back } = this.elements;
    this.opener = link;
    prompt.textContent = `$ compose explain ${code}`;
    report.hidden = summary.hidden = true;
    explanation.hidden = back.hidden = false;
    explanation.replaceChildren();
    let content: Node;
    try {
      content =
        (await loadExplanation(code, EXPLANATION_LEVEL)) ?? paragraph(`No error code found for ${code}`);
    } catch {
      content = paragraph("The explanation could not be loaded. Check your connection and try again.");
    }
    // Another explanation, or a return to the report, supersedes this one.
    if (this.opener !== link) return;
    explanation.replaceChildren(content);
    explanation.scrollTop = 0;
    explanation.focus();
  }

  /** Returns from an explanation to the report, and focus to the link that opened it. */
  private closeExplanation() {
    const { prompt, report, summary, explanation, back } = this.elements;
    const opener = this.opener;
    if (!opener) return;
    this.opener = null;
    explanation.hidden = back.hidden = true;
    explanation.replaceChildren();
    report.hidden = summary.hidden = false;
    const name = this.view.state.field(reportField)?.name;
    prompt.textContent = name ? `$ compose check ${name}` : "";
    // A report that arrived meanwhile replaced the link; the editor is the next best place.
    if (opener.isConnected) opener.focus();
    else this.view.focus();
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
