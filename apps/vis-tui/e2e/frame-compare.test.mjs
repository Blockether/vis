import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { test } from 'node:test';
import { fileURLToPath } from 'node:url';

const comparator = fileURLToPath(new URL('./frame-compare.mjs', import.meta.url));
const grid = {
  format: 'vis-tui-grid/1', cols: 1, rows: 1, theme: 'dark',
  cursor: { row: 0, col: 0, visible: true },
  styles: [{ fg: 'default' }, { fg: 'ansi:1' }], lines: [[['X', 0]]],
};

function captures(t) {
  const root = mkdtempSync(join(tmpdir(), 'frame-compare-'));
  t.after(() => rmSync(root, { recursive: true }));
  const left = join(root, 'left');
  const right = join(root, 'right');
  mkdirSync(left);
  mkdirSync(right);
  return {
    write(dir, name, changes = {}) {
      writeFileSync(join(dir === 'left' ? left : right, `${name}.json`),
        JSON.stringify({ ...grid, ...changes }));
    },
    compare() {
      return spawnSync(process.execPath, [comparator, left, right], { encoding: 'utf8' });
    },
  };
}

test('compares resolved cell styles, not table indexes or capture paths', (t) => {
  const { write, compare } = captures(t);
  write('left', '01-ready', { source: { input: 'left.tuid' } });
  write('right', '01-ready', {
    source: { input: 'right.tuid' }, styles: [...grid.styles].reverse(), lines: [[['X', 1]]],
  });
  const { status, stdout, stderr } = compare();
  assert.equal(status, 0, stderr);
  assert.match(stdout, /Matched 1\/1/);
});

test('reports style and cursor changes and a missing grid', (t) => {
  const { write, compare } = captures(t);
  write('left', '01-ready');
  write('left', '02-parked');
  write('right', '01-ready', {
    cursor: { ...grid.cursor, visible: false }, lines: [[['X', 1]]],
  });
  const { status, stdout, stderr } = compare();
  assert.equal(status, 1);
  assert.match(stdout, /Matched 0\/2/);
  assert.match(stderr, /Differing grids: 01-ready, 02-parked/);
  assert.match(stderr, /First differing grid: 01-ready/);
  assert.match(stderr, /cursor: .*"visible":true.* -> .*"visible":false/);
  assert.match(stderr, /Row 1:[\s\S]*"fg":"default"[\s\S]*"fg":"ansi:1"/);
});
