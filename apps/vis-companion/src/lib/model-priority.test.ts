import { expect, it } from 'vitest';
import { availableChoices, parsePriority, resolvePriority } from './model-priority';
import type { ModelsValue } from './wire.generated';

const fleet = [{ id: 'a', models: ['x', 'y'] }, { id: 'b', models: ['x'] }];
const [x, y, other] = availableChoices(fleet, {});
const presets = { quality: [x, y], balanced: [other, y, x, y], cost: [y] };
const value: ModelsValue = { mode: 'recommended', preset: 'balanced', custom: [x, other] };

it('filters by provider and keeps the first rank for each pair', () => {
  const choices = availableChoices(fleet, { a: ['y'] });
  expect(resolvePriority(value, presets, choices)).toEqual([other, y]);
  expect(resolvePriority({ ...value, mode: 'custom' }, presets, choices)).toEqual([other]);
  expect(availableChoices(fleet, { a: [], b: [] })).toEqual([]);
});

it('only seeds a new custom order, never an intentionally empty one', () => {
  const custom = { ...value, mode: 'custom' } as const;
  expect(resolvePriority({ ...custom, custom: null }, presets, [x, y])).toEqual([y, x]);
  expect(resolvePriority({ ...custom, custom: [] }, presets, [x, y])).toEqual([]);
  expect(resolvePriority(value, presets, [])).toEqual([]);
});

it('reads two accounts of one model as two routes', () => {
  const custom = [{ ...x, account: 'work' }, x, { ...x, account: 'home' }, { ...x, account: 'work' }];
  const read = parsePriority({ mode: 'custom', preset: 'balanced', custom });
  expect(read.custom).toEqual(custom);
  expect(resolvePriority(read, presets, [x])).toEqual(custom.slice(0, 3));
});
