import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const query = (fixture) => execFileSync(process.env.TREE_SITTER_CLI ?? 'tree-sitter', [
  'query', resolve(root, '../editors/zed/languages/compose/indents.scm'), fixture,
], { cwd: root, encoding: 'utf8' });
const output = query('test/indents.cmps');
const captures = /capture:\s+(?:\d+\s+-\s+)?(indent|end), start: \((\d+), (\d+)\), end: \((\d+), (\d+)\)/g;
let count = 0;
for (const match of output.split(/\s*pattern: \d+/).slice(1)) {
  const nodes = [...match.matchAll(captures)].map((capture) => ({
    name: capture[1], start: [+capture[2], +capture[3]], end: [+capture[4], +capture[5]],
  }));
  const indent = nodes.find(node => node.name === 'indent');
  assert(indent, 'Every indentation match must define its range');
  const end = nodes.find(node => node.name === 'end');
  assert(end, `Closing delimiter at row ${indent.end[0] + 1} must end the indentation range before itself`);
  // Zed's @end moves the range boundary to this node's start. Without it,
  // the closing delimiter remains inside @indent and receives an extra level.
  assert.deepEqual(end.start, [indent.end[0], indent.end[1] - 1], 'Indentation must stop before the closing delimiter');
  assert.deepEqual(end.end, indent.end, 'The range end must capture the closing delimiter, not a child');
  if (count === 0) {
    assert.deepEqual(indent.start, [0, 0]);
    assert.deepEqual(end.start, [2, 0], 'The blank line inside an empty block remains within the indentation range');
  }
  count++;
}
assert(count >= 12, 'Exercise empty/nested blocks, all delimiter kinds, and signature/import lists');
const incomplete = [...query('test/indents-incomplete.cmps').matchAll(captures)];
assert.equal(incomplete.filter(capture => capture[1] === 'indent').length, 1,
  'An unfinished import group must still indent its contents');
assert(!incomplete.some(capture => capture[1] === 'end'), 'An unfinished import group has no closing delimiter');
console.log(`${count} indentation ranges exclude their closing delimiters.`);
