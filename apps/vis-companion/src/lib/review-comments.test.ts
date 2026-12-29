import { expect, it } from 'vitest';
import { reviewAnchor, reviewLocation } from './review-comments';
import type { ReviewSnapshot, ViewAnchor } from './wire.generated';

const path = 'main.ts';
const point: ViewAnchor = { path, side: 'new', line: 2 };
const extra = Array.from({ length: 10 }, (_, n) => `+extra ${n}`);

function patch(rows: string[], name = path): ReviewSnapshot {
  const added = rows.filter((s) => s.startsWith('+')).length;
  const removed = rows.filter((s) => s.startsWith('-')).length;
  const diff = [`--- a/${name}`, `+++ b/${name}`, `@@ -1,${rows.length - added} +1,${rows.length - removed} @@`, ...rows].join('\n');
  return { files: [{ path: name, added, removed, diff }], checkpoints: [], revision: diff };
}

it('uses neighbours to distinguish a repeated line and refuses the surviving copy after deletion', () => {
  const block = ['+first()', '+return true', '+endFirst()'];
  const other = ['+second()', '+return true', '+endSecond()'];
  const location = reviewLocation(patch([...block, ...other]), point)!;
  expect(reviewAnchor(patch([...other, ...extra, ...block]), location)).toEqual({ ...point, line: 15 });
  expect(reviewAnchor(patch(other), location)).toBeUndefined();
  expect(reviewAnchor(patch([...block, ...block]), location)).toBeUndefined();
});

it('moves a whole range and refuses a change between the ends', () => {
  const range = { ...point, start_line: 2, line: 4 };
  const lines = [' first', '+begin', '+check', '+end'];
  const location = reviewLocation(patch(lines), range)!;
  expect(reviewAnchor(patch([...extra, ...lines]), location)).toEqual({ ...range, start_line: 12, line: 14 });
  expect(reviewAnchor(patch([' first', '+begin', '+skip', '+end']), location)).toBeUndefined();
});

it('resolves the old and new sides of a range independently', () => {
  const range: ViewAnchor = { ...point, start_side: 'old', start_line: 2 };
  const lines = [' first', '-old', '+new'];
  const location = reviewLocation(patch(lines), range)!;
  expect(reviewAnchor(patch([...extra, ...lines]), location)).toEqual({ ...range, line: 12 });
});

it('never switches file or side and can find a missing fragment again', () => {
  const lines = [' first', '-replaced', '+replaced'];
  const location = reviewLocation(patch(lines), { ...point, side: 'old' })!;
  expect(reviewAnchor(patch(lines, 'other.ts'), location)).toBeUndefined();
  expect(reviewAnchor(patch([' first', '-something else', '+replaced']), location)).toBeUndefined();
  expect(reviewAnchor(patch([...extra, ...lines]), location)).toEqual({ ...point, side: 'old' });
});
