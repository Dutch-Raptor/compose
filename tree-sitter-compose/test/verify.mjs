import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { readdirSync } from 'node:fs';
import { dirname, resolve, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const run = (...args) => execFileSync('tree-sitter', args, { cwd: root, encoding: 'utf8' });
process.stdout.write(run('test'));
const queries = resolve(root, '../editors/zed/languages/compose');
for (const query of ['brackets', 'indents', 'overrides']) {
  run('query', '--quiet', join(queries, `${query}.scm`), 'test/highlights.cmps');
}
const output = run('query', join(queries, 'highlights.scm'), 'test/highlights.cmps');
for (const [capture, text] of [
  ['comment.doc', '/// Documentation'], ['keyword', 'fn'],
  ['function', 'identity'], ['type', 'T'], ['variable', 'café'],
  ['number', '1'], ['operator', '..='], ['number', '1.0e-2'],
  ['boolean', 'true'], ['boolean', 'false'], ['string.escape', '\\n'],
  ['function', 'if'], ['function', 'println'], ['comment', '/* fn hidden() */'],
]) {
  assert(output.split('\n').some(line => line.includes(` - ${capture},`) && line.endsWith('text: `' + text + '`')),
    `Missing ${capture} capture for ${JSON.stringify(text)}`);
}
assert(!output.split('\n').some(line => line.endsWith('text: `hidden`')), 'Comment contents must not be highlighted as code');
function examples(dir) {
  return readdirSync(dir, { withFileTypes: true }).flatMap(entry => {
    const path = join(dir, entry.name);
    return entry.isDirectory() ? examples(path) : path.endsWith('.cmps') ? [path] : [];
  });
}
const files = examples(resolve(root, '../examples'));
run('parse', '--quiet', ...files);
console.log(`All queries compile, highlight captures pass, and ${files.length} examples parse without errors.`);
