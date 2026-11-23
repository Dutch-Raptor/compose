// Renders every diagnostic-code explanation to HTML into
// src/generated/explanations.json, which the playground loads on demand.
//
// `compose explain --format json` fills in each explanation's examples with
// the current compiler, so this runs again after the compiler changes.
import { execFileSync } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { dirname, join } from "node:path";

const web = dirname(dirname(fileURLToPath(import.meta.url)));
const root = dirname(web);
const out = join(web, "src", "generated");

const json = execFileSync(
  "cargo",
  ["run", "--quiet", "--package", "compose-cli", "--bin", "compose", "--", "explain", "--format", "json"],
  { cwd: root, stdio: ["ignore", "pipe", "inherit"], encoding: "utf8", maxBuffer: 64 * 1024 * 1024 },
);
const count = Object.keys(JSON.parse(json)).length;
mkdirSync(out, { recursive: true });
writeFileSync(join(out, "explanations.json"), json);
console.log(`explanations.json: ${count} codes`);
