// Loads the explanations `compose explain` prints, rendered to HTML at build
// time by `pnpm explanations`. The catalog is a separate chunk fetched the
// first time an explanation is opened.

let catalog: Promise<Record<string, string>> | undefined;

/**
 * Resolves to `code`'s explanation as a document fragment whose headings start
 * at `level`, or `null` when no explanation exists for `code`. Rejects when the
 * catalog cannot be fetched.
 */
export async function loadExplanation(code: string, level: number): Promise<DocumentFragment | null> {
  catalog ??= import("../generated/explanations.json").then(
    (module) => module.default as Record<string, string>,
  );
  const html = (await catalog)[code];
  if (html === undefined) return null;
  // The HTML comes from this site's own build, not from the user.
  const template = document.createElement("template");
  template.innerHTML = html;
  const fragment = template.content;
  // Explanations use h1, h3, and h4; renumber the levels in use from `level`
  // so the explanation nests under the page's own headings without gaps.
  const headings = [...fragment.querySelectorAll<HTMLElement>("h1, h2, h3, h4, h5, h6")];
  const levels = [...new Set(headings.map((heading) => Number(heading.tagName[1])))].sort();
  for (const heading of headings) {
    const renumbered = document.createElement(`h${Math.min(6, level + levels.indexOf(Number(heading.tagName[1])))}`);
    renumbered.append(...heading.childNodes);
    heading.replaceWith(renumbered);
  }
  return fragment;
}
