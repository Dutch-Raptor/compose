// Example programs offered in the playground, read from the repository's
// `examples/playground/` directory so they stay checked against the compiler.

const files = import.meta.glob<string>("../../../examples/playground/*.cmps", {
  query: "?raw",
  import: "default",
  eager: true,
});

/** One example the playground can open. */
export interface Example {
  /** Stable identifier, also the file name without extension. */
  id: string;
  /** Short label for the example picker. */
  title: string;
  /** The picker group: features check cleanly, mistakes show diagnostics on purpose. */
  group: "Features" | "Mistakes";
  /** Program text. */
  source: string;
}

/** Curated examples, in picker order. The first opens when no program is shared. */
const CURATED: [id: string, title: string, group: Example["group"]][] = [
  ["tour", "A first look", "Features"],
  ["inference", "Type inference", "Features"],
  ["interfaces", "Interfaces and extensions", "Features"],
  ["functions", "Functions as values", "Features"],
  ["generics", "Generics and conversions", "Features"],
  ["type-errors", "Type errors", "Mistakes"],
  ["syntax-errors", "Syntax errors", "Mistakes"],
  ["interface-errors", "Interface errors and warnings", "Mistakes"],
];

export const examples: Example[] = CURATED.map(([id, title, group]) => {
  const source = files[`../../../examples/playground/${id}.cmps`];
  // Fails the build rather than quietly dropping a renamed example.
  if (source === undefined) throw new Error(`examples/playground/${id}.cmps does not exist`);
  return { id, title, group, source };
});

/** The picker's groups, in order, with their examples. */
export const exampleGroups = Map.groupBy(examples, (example) => example.group);
