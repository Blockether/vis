import { afterEach, describe, expect, it } from 'vitest';

import {
  applyListScroll,
  forgetListScroll,
  markListScroll,
} from './list-scroll';
import type { ScrollBox } from './reading-position';

// Regression: when opening a session unmounted the list, a reader forty rows
// down returned to `scrollTop = 0`. The mark also restores the same row when a
// mounted list's hidden scroll box loses its offset.

function box(scrollTop: number, scrollHeight: number, clientHeight: number): ScrollBox {
  return { scrollTop, scrollHeight, clientHeight };
}

afterEach(() => forgetListScroll());

describe('markListScroll', () => {
  it('has nothing to remember about a list parked at the top', () => {
    expect(markListScroll(box(0, 5000, 800), { id: 's7', offset: 0 })).toBeNull();
    expect(markListScroll(box(2, 5000, 800), { id: 's7', offset: 0 })).toBeNull();
  });
});

describe('applyListScroll', () => {
  it('puts the anchored row back under the top edge, wherever it moved to', () => {
    // The session you just left jumps to the top of the fleet, so every row
    // below it shifts: the remembered PIXEL is one row off, the row is not.
    const viewport = box(0, 5000, 800);

    const applied = applyListScroll(
      viewport,
      { top: 1200, anchor: { id: 's7', offset: -20 } },
      () => 1400,
    );

    expect(applied).toBe(true);
    expect(viewport.scrollTop).toBe(1420);
  });

  it.each([
    ['the anchor is gone', 5000, 'deleted', true, 1200],
    ['the list is still loading', 800, 's7', false, 0],
  ])('restores a saved offset when %s', (_name, height, id, applied, top) => {
    const viewport = box(0, height, 800);

    const restored = applyListScroll(viewport, { top: 1200, anchor: { id, offset: -20 } }, () => null);

    expect(restored).toBe(applied);
    expect(viewport.scrollTop).toBe(top);
  });

  it('scrolls as far as it can, and says it is not done, while rows are still arriving', () => {
    const viewport = box(0, 1500, 800);

    const applied = applyListScroll(viewport, { top: 1200, anchor: null }, () => null);

    expect(applied).toBe(false);
    expect(viewport.scrollTop).toBe(700);
  });

  it('never scrolls past the end of a list that really did get shorter', () => {
    const viewport = box(0, 1000, 800);

    applyListScroll(viewport, { top: 5000, anchor: null }, () => null);

    expect(viewport.scrollTop).toBe(200);
  });

  it('clamps an anchor correction to the top of the list', () => {
    const viewport = box(300, 5000, 800);

    applyListScroll(viewport, { top: 300, anchor: { id: 's7', offset: 0 } }, () => -900);

    expect(viewport.scrollTop).toBe(0);
  });
});

