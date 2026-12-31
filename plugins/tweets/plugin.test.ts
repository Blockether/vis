import { expect, it } from 'vitest';
import { plugin } from './plugin';
import { isAction } from './contract';

it('keeps new drafts first and edits only the revision the writer opened', () => {
  const empty = plugin.initial();
  const first = plugin.invoke({ id: 'tweets', state: empty, request: { kind: 'add', text: 'First' } });
  const second = plugin.reduce(first, { kind: 'add', text: 'Second' });
  const draft = first.drafts[0];
  const change = { kind: 'edit', id: draft.id, version: draft.version, text: 'Edited' } as const;
  const edited = plugin.reduce(second, change);
  expect(edited.drafts.map(item => item.text)).toEqual(['Edited', 'Second']);
  expect(empty.drafts).toEqual([]);
  expect(() => plugin.reduce(edited, change)).toThrow(/changed/);
  expect(() => plugin.reduce(edited, { ...draft, kind: 'delete' })).toThrow(/changed/);
  const saved = edited.drafts[0];
  const deleted = plugin.reduce(edited, { kind: 'delete', id: saved.id, version: saved.version });
  expect(deleted.drafts.map(item => item.text)).toEqual(['Second']);
  expect(() => plugin.reduce(deleted, change)).toThrow(/removed/);
});

it('keeps oversized posts editable while rejecting blank drafts and undeclared commands', () => {
  expect(isAction({ kind: 'add', text: 'A'.repeat(281) })).toBe(true);
  for (const action of [{ kind: 'add', text: '  ' }, { kind: 'publish', text: 'Hi' },
    { kind: 'add', text: 'X'.repeat(4001) }, { kind: 'delete', id: '1' }]) {
    expect(isAction(action)).toBe(false);
  }
});
