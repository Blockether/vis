import { expect, it } from 'vitest';
import fixture from '../../../../contract/fixtures/expr-cases.json';
import { applyActions, compileActions, compileExpr } from './live-expr';
import type { JsonObject } from './unchecked';
import type { JsonValue } from './wire.generated';

type Case = { name: string; state: JsonObject; item?: JsonValue; expect: JsonValue };
const rows = <T,>(json: object[]) => json as T[];
const cases = rows<Case & { expr: JsonValue }>(fixture.cases);
const errors = rows<{ name: string; expr: JsonValue; has_item?: boolean; error: object }>(fixture.errors);
const actions = rows<Case & { on: JsonValue; is_refused?: boolean }>(fixture.actions);

it.each(cases)('evaluates $name', (test) => {
  const { expr, state, item, expect: result } = test;
  expect(compileExpr(expr, 'item' in test).eval({ state, item, index: 3 })).toEqual(result);
});

it.each(errors)('refuses $name', (test) => {
  expect(() => compileExpr(test.expr, test.has_item)).toThrow(expect.objectContaining(test.error));
});

it.each(actions)('applies $name', (test) => {
  const next = applyActions(compileActions(test.on, 'item' in test), { state: test.state, item: test.item, index: 3 });
  expect(next).toEqual(test.expect);
  if (test.is_refused) expect(next).toBe(test.state);
});

it.each(fixture.action_errors)('refuses $name', (test) => {
  expect(() => compileActions(test.on)).toThrow(expect.objectContaining(test.error));
});


it('limits JSON bytes after the whole batch, not after each write', () => {
  const state = { s: '' };
  const set = (value: string) => ({ $set: ['/s', value] });
  const exact = 'λ'.repeat(32_764);
  const tooBig = `${exact}x`;
  const run = (...on: unknown[]) => applyActions(compileActions(on), { state });
  expect(run(set(tooBig))).toBe(state);
  expect(run(set(exact))).toEqual({ s: exact });
  expect(run(set(tooBig), set('ok'))).toEqual({ s: 'ok' });
});
