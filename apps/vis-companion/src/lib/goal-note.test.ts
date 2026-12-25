import { expect, it } from 'vitest';
import { goalNote } from './goal-note';

it('keeps the first paragraph and leaves the table out', () => {
  expect(goalNote('The five largest\nfiles:\n\n| Lines | File |\n| --- | --- |\n| 2907 | `a.ts` |')).toBe('The five largest files:');
  expect(goalNote('## Result\n\n```sh\nls\n\npwd\n```\n\nAll done.')).toBe('All done.');
  expect(goalNote('| a |\n| --- |')).toBeUndefined();
});

it('cuts a long paragraph at a word and outside a code span', () => {
  expect(goalNote('word '.repeat(80))).toMatch(/ word…$/);
  expect(goalNote(`${'word '.repeat(45)}\`a long code span that ends after the limit\``)).toMatch(/word…$/);
});
