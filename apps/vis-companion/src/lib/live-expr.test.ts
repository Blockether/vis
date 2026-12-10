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
  expect(applyActions(compileActions(test.on, 'item' in test), { state: test.state, item, index: 3 })).toEqual(test.expect);
});

it.each(fixture.action_errors)('refuses $name', (test) => {
  expect(() => compileActions(test.on)).toThrow(expect.objectContaining(test.error));
});
