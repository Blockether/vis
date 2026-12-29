import { describe, expect, it } from 'vitest';

import { inside, MIN_H, MIN_W, openingBox } from './floating-box';

/** The pane of a desk: the session list takes the left, so the pane is narrower than the window. */
const PANE = { w: 1_024, h: 780 };

describe('openingBox', () => {
  it('opens inside the pane that holds it, not inside the whole window', () => {
    const box = openingBox(PANE);
    expect(box.w).toBeGreaterThan(0);
    expect(box.x).toBeGreaterThanOrEqual(0);
    expect(box.x + box.w).toBeLessThanOrEqual(PANE.w);
    expect(box.y + box.h).toBeLessThanOrEqual(PANE.h);
  });

  it('never hangs off a pane narrower than the smallest window', () => {
    const box = openingBox({ w: 300, h: 500 });
    expect(box.w).toBeLessThanOrEqual(300);
    expect(box.h).toBeLessThanOrEqual(500);
    expect(box.x + box.w).toBeLessThanOrEqual(300);
  });

  it('keeps the smallest window on a pane that has the room for it', () => {
    const box = openingBox({ w: 1_100, h: 900 });
    expect(box.w).toBeGreaterThanOrEqual(MIN_W);
    expect(box.h).toBeGreaterThanOrEqual(MIN_H);
    expect(box.x + box.w).toBeLessThanOrEqual(1_100);
  });
});

describe('inside', () => {
  it('keeps the window usable after a resize past its opposite corner', () => {
    const box = inside({ x: 50, y: 30, w: -10, h: 12 }, PANE);
    expect(box).toEqual({ x: 50, y: 30, w: MIN_W, h: MIN_H });
  });

  it('counts from the pane when the window was dragged past its right edge', () => {
    const dragged = inside({ x: 900, y: 40, w: 800, h: 600 }, PANE);
    expect(dragged.x + dragged.w).toBeLessThanOrEqual(PANE.w);
    expect(dragged.w).toBe(800);
  });

  it('pulls the window back when the pane shrinks under it', () => {
    const shrunk = inside({ x: 200, y: 300, w: 800, h: 600 }, { w: 500, h: 400 });
    expect(shrunk.x + shrunk.w).toBeLessThanOrEqual(500);
    expect(shrunk.y + shrunk.h).toBeLessThanOrEqual(400);
  });

  it('never sends the window off the top left corner', () => {
    const pulled = inside({ x: -300, y: -200, w: 600, h: 400 }, PANE);
    expect(pulled.x).toBe(0);
    expect(pulled.y).toBe(0);
  });
});
