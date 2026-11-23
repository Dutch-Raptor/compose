// Example programs offered in the playground, read from the repository's
// `examples/` directory so they stay checked against the compiler.

const files = import.meta.glob<string>("../../../examples/*.cmps", {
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
  /** Program text. */
  source: string;
}

/** Curated examples, in picker order. Each must check without errors. */
const CURATED: [id: string, title: string][] = [
  ["main", "Generics and collections"],
  ["general_interfaces", "Interfaces"],
  ["output_callables", "Variadic output"],
  ["assert", "Assertions"],
];

export const examples: Example[] = CURATED.flatMap(([id, title]) => {
  const source = files[`../../../examples/${id}.cmps`];
  return source === undefined ? [] : [{ id, title, source }];
});
