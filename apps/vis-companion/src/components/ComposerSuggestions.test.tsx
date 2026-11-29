// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';

import type { SlashCommand } from '../lib/types';
import { ComposerSuggestions } from './ComposerSuggestions';

afterEach(cleanup);

const HEADER = 36;
const ROW = 40;
const commands = Array.from({ length: 10 }, (_, i) => ({ name: `/c${i}`, doc: `Command ${i}` }) as SlashCommand);

function list(selectedIndex: number) {
  return <ComposerSuggestions kind="slashes" items={commands} selectedIndex={selectedIndex} onSelect={() => {}} />;
}

/** Give jsdom the box layout that a browser computes: a sticky header and equal rows in a 200 px list. */
function layOut(box: HTMLElement) {
  const fix = (element: Element, name: string, value: number) =>
    Object.defineProperty(element, name, { configurable: true, value });
  fix(box, 'clientHeight', 200);
  fix(box.firstElementChild!, 'offsetHeight', HEADER);
  screen.getAllByRole('option').forEach((option, i) => {
    fix(option, 'offsetTop', HEADER + i * ROW);
    fix(option, 'offsetHeight', ROW);
  });
}

// Regression: the arrow keys moved the selection out of view, and the list did not scroll after it.
it('keeps the row that the arrow keys select in view below the sticky header', () => {
  const view = render(list(0));
  const box = screen.getByRole('listbox');
  layOut(box);

  view.rerender(list(7));
  expect(box.scrollTop).toBe(HEADER + 8 * ROW - 200);

  view.rerender(list(1));
  expect(box.scrollTop).toBe(ROW);
});
