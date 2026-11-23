// Builds compose-wasm and generates its JavaScript glue into src/wasm.
//
// Fails when the gzipped module exceeds the download budget, so size
// regressions are caught before they reach the site.
import { execFileSync } from "node:child_process";
import { readFileSync } from "node:fs";
import { gzipSync } from "node:zlib";
import { fileURLToPath } from "node:url";
import { dirname, join } from "node:path";

const web = dirname(dirname(fileURLToPath(import.meta.url)));
const root = dirname(web);
const out = join(web, "src", "wasm");
const BUDGET = 1024 * 1024; // gzipped bytes

const run = (command, args) =>
  execFileSync(command, args, { cwd: root, stdio: "inherit" });

run("cargo", [
  "build",
  "--package", "compose-wasm",
  "--target", "wasm32-unknown-unknown",
  "--profile", "wasm",
]);
run("wasm-bindgen", [
  "--target", "web",
  "--no-typescript",
  "--out-dir", out,
  join(root, "target", "wasm32-unknown-unknown", "wasm", "compose_wasm.wasm"),
]);

const wasm = readFileSync(join(out, "compose_wasm_bg.wasm"));
const gzipped = gzipSync(wasm, { level: 9 }).length;
const kib = (bytes) => `${(bytes / 1024).toFixed(0)} KiB`;
console.log(`compose_wasm_bg.wasm: ${kib(wasm.length)}, ${kib(gzipped)} gzipped (budget ${kib(BUDGET)})`);
if (gzipped > BUDGET) {
  console.error("The language server module is over its download budget.");
  process.exit(1);
}
