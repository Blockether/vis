// Compare the named checkpoints, not the scheduler-dependent raw frame count.
import assert from 'node:assert/strict';
import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { isDeepStrictEqual } from 'node:util';

function grids(dir) {
  const files = readdirSync(dir).filter((file) => file.endsWith('.json'));
  assert(files.length, `No checkpoint grids in ${dir}`);
  return new Map(files.map((file) => {
    const { format, cols, rows, theme, cursor, lines, styles } =
      JSON.parse(readFileSync(join(dir, file), 'utf8'));
    assert.equal(format, 'vis-tui-grid/1', `${dir}/${file}`);
    // Resolve each run's local style index; do not compare capture paths or style table IDs.
    return [file.slice(0, -5), {
      cols, rows, theme, cursor,
      lines: lines.map((line) => line.map(([text, index]) => [text, styles[index]])),
    }];
  }));
}

function diff(name, left, right) {
  console.error(`First differing grid: ${name}`);
  if (!left || !right) {
    console.error(`Missing on ${left ? 'right' : 'left'}`);
    return;
  }
  for (const key of ['cols', 'rows', 'theme', 'cursor']) {
    if (!isDeepStrictEqual(left[key], right[key])) {
      console.error(`${key}: ${JSON.stringify(left[key])} -> ${JSON.stringify(right[key])}`);
    }
  }
  for (let i = 0; i < Math.max(left.rows, right.rows); i++) {
    const a = left.lines[i];
    const b = right.lines[i];
    if (isDeepStrictEqual(a, b)) continue;
    console.error(`Row ${i + 1}:`);
    console.error(`- ${JSON.stringify(a)}`);
    console.error(`+ ${JSON.stringify(b)}`);
  }
}

assert.equal(process.argv.length, 4, 'Usage: node frame-compare.mjs LEFT_DIR RIGHT_DIR');
const left = grids(process.argv[2]);
const right = grids(process.argv[3]);
const names = [...new Set([...left.keys(), ...right.keys()])].sort();
const different = names.filter((name) => !isDeepStrictEqual(left.get(name), right.get(name)));
console.log(`Matched ${names.length - different.length}/${names.length} checkpoint grids`);
if (different.length) {
  console.error(`Differing grids: ${different.join(', ')}`);
  const [first] = different;
  diff(first, left.get(first), right.get(first));
  process.exitCode = 1;
}
