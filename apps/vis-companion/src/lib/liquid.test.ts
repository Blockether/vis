import { expect, it } from 'vitest';
import { flow, liquidAt } from './liquid';

/** Run frames until the liquid rests, and keep what it did on the way. */
function pour(from: number, to: number) {
  const liquid = liquidAt(from);
  let seconds = 0;
  let bend = 0;
  let gap = 0;
  while (flow(liquid, to, 1 / 60) && seconds < 10) {
    seconds += 1 / 60;
    const [front, , deep] = liquid.layers;
    bend = Math.max(bend, ...front!.bend.map(Math.abs));
    gap = Math.max(gap, Math.abs(front!.x - deep!.x));
  }
  return { liquid, seconds, bend, gap };
}

it('swings on a move, trails inside, and comes to rest flat at the level', () => {
  const { liquid, seconds, bend, gap } = pour(120, 240);
  expect(bend).toBeGreaterThan(4);
  expect(gap).toBeGreaterThan(20);
  expect(seconds).toBeGreaterThan(0.4);
  expect(seconds).toBeLessThan(2.5);
  for (const { x, bend: rest } of liquid.layers) {
    expect(x).toBeCloseTo(240, 0);
    for (const value of rest) expect(Math.abs(value)).toBeLessThanOrEqual(0.2);
  }
});

it('stays finite across the widest row and a page that slept', () => {
  const liquid = liquidAt(0);
  flow(liquid, 2000, 60);
  flow(liquid, 0, 60);
  for (const { x, bend } of liquid.layers) {
    expect(Number.isFinite(x)).toBe(true);
    for (const value of bend) expect(Math.abs(value)).toBeLessThanOrEqual(24);
  }
});

it('does not move where it already stands', () => {
  expect(flow(liquidAt(80), 80, 1 / 60)).toBe(false);
});
