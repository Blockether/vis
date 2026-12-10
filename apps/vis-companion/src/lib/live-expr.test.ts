import { expect, it } from 'vitest';
import fixture from '../../../../contract/fixtures/expr-cases.json';
import { applyActions, compileActions, compileExpr } from './live-expr';

it.each(fixture.cases)('evaluates $name', (test) => {
  const { expr, state, expect: result } = test;
  const item = 'item' in test ? test.item : undefined;
  expect(compileExpr(expr, 'item' in test).eval({ state, item, index: 3 })).toEqual(result);
});

it.each(fixture.errors)('refuses $name', (test) => {
  expect(() => compileExpr(test.expr, test.has_item)).toThrow(expect.objectContaining(test.error));
});

it.each(fixture.actions)('applies $name', (test) => {
  const item = 'item' in test ? test.item : undefined;
  const next = applyActions(compileActions(test.on, 'item' in test), { state: test.state, item, index: 3 });
  expect(next).toEqual(test.expect);
  if ('is_refused' in test && test.is_refused) expect(next).toBe(test.state);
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
