// Zed loads grammars from Git revisions, including for local dev extensions.
// Snapshot only the generated parser into an isolated, ignored repository.
import { mkdirSync, copyFileSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { execFileSync } from 'node:child_process';

const root = dirname(fileURLToPath(import.meta.url));
const grammar = resolve(root, '../../tree-sitter-compose');
const snapshot = join(root, 'grammar-repository');
mkdirSync(join(snapshot, 'src/tree_sitter'), { recursive: true });
for (const file of ['src/parser.c', 'src/node-types.json', 'src/grammar.json', 'src/tree_sitter/parser.h']) {
  copyFileSync(join(grammar, file), join(snapshot, file));
}
const git = (...args) => execFileSync('git', args, { cwd: snapshot, encoding: 'utf8' }).trim();
git('init', '--quiet');
git('add', 'src');
git('-c', 'user.name=Compose grammar snapshot', '-c', 'user.email=compose@localhost',
  '-c', 'commit.gpgsign=false', 'commit', '--quiet', '--allow-empty', '-m', 'Snapshot Compose highlighting grammar');
const manifest = readFileSync(join(root, 'extension.toml.in'), 'utf8')
  .replace('@GRAMMAR_REPOSITORY@', pathToFileURL(snapshot).href)
  .replace('@GRAMMAR_REV@', git('rev-parse', 'HEAD'));
writeFileSync(join(root, 'extension.toml'), manifest);
console.log(`In Zed, run "zed: install dev extension" and select:\n${root}`);
