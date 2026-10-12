import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { readdirSync, readFileSync } from 'node:fs';
import { dirname, resolve, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import './indents.mjs';

const root = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const treeSitter = process.env.TREE_SITTER_CLI ?? 'tree-sitter';
const run = (...args) => execFileSync(treeSitter, args, { cwd: root, encoding: 'utf8' });
process.stdout.write(run('test'));
const queries = resolve(root, '../editors/zed/languages/compose');
for (const query of ['brackets', 'indents', 'overrides', 'textobjects']) {
  run('query', '--quiet', join(queries, `${query}.scm`), 'test/highlights.cmps');
}
const runnables = run('query', join(queries, 'runnables.scm'), 'test/runnables.cmps');
const runCaptures = runnables.split('\n').filter(line => line.includes(' - run,'));
assert.equal(runCaptures.length, 3, 'Only the three root-level zero-parameter main definitions should expose a check action');
for (const [index, capture] of runCaptures.entries()) {
  assert(capture.includes(`start: (${index + 1},`) && capture.endsWith('text: `main`'),
    `Unexpected runnable capture: ${capture}`);
}
const tasks = JSON.parse(readFileSync(join(queries, 'tasks.json'), 'utf8'));
const task = tasks.find(task => task.tags?.includes('compose-check'));
assert(task, 'The check tag must have a matching terminal task');
assert.equal(task.command, 'compose');
assert.deepEqual(task.args, ['check', '$ZED_FILE']);
assert.equal(task.cwd, '$ZED_DIRNAME');
assert.equal(task.save, 'all', 'Imported module edits must be saved before checking');
assert.equal(task.reveal, 'always');
assert.equal(task.hide, 'never');
const output = run('query', join(queries, 'highlights.scm'), 'test/highlights.cmps');
for (const [capture, text] of [
  ['comment.doc', '/// Documentation'], ['keyword', 'fn'],
  ['function', 'identity'], ['type', 'T'], ['variable', 'café'],
  ['number', '1'], ['operator', '..='], ['number', '1.0e-2'],
  ['boolean', 'true'], ['boolean', 'false'], ['string.escape', '\\n'],
  ['function', 'if'], ['function', 'println'], ['keyword', 'class'],
  ['keyword', 'extension'], ['keyword', 'interface'], ['keyword', 'impl'],
  ['keyword', 'self'], ['comment', '/* fn hidden() */'],
  ['keyword', 'mod'], ['keyword', 'use'], ['keyword', 'where'],
  ['keyword', 'concrete'], ['function', 'make'], ['type', 'Builder'],
  ['variable.parameter', 'suffix'], ['variable.parameter', 'callback'],
  ['function', 'display'], ['type', 'Record'],
  ['type.builtin', '!'], ['type.builtin', '()'],
  ['operator', '...'], ['operator', '?'], ['operator', '+'],
]) {
  assert(output.split('\n').some(line => line.includes(` - ${capture},`) && line.endsWith('text: `' + text + '`')),
    `Missing ${capture} capture for ${JSON.stringify(text)}`);
}
assert(!output.split('\n').some(line => line.endsWith('text: `hidden`')), 'Comment contents must not be highlighted as code');
const textobjects = run('query', join(queries, 'textobjects.scm'), 'test/highlights.cmps');
for (const capture of ['class.around', 'class.inside', 'function.around', 'function.inside']) {
  assert(textobjects.split('\n').some(line => line.includes(` - ${capture},`)),
    `Missing ${capture} text-object capture`);
}
function examples(dir) {
  return readdirSync(dir, { withFileTypes: true }).flatMap(entry => {
    const path = join(dir, entry.name);
    return entry.isDirectory() ? examples(path) : path.endsWith('.cmps') ? [path] : [];
  });
}
const files = examples(resolve(root, '../examples'));
run('parse', '--quiet', ...files);
console.log(`All queries compile, highlighting and check-action tests pass, and ${files.length} examples parse without errors.`);
