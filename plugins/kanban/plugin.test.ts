import { runInNewContext } from 'node:vm';
import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { isAction, isBoard, manifest, maxCards, maxTitleLength, type KanbanInvocation } from './contract';
import { plugin } from './plugin';
import metadata from './plugin.json';

it('keeps the installed manifest and the agent symbols in step', () => {
  expect(metadata).toEqual(manifest);
  expect(manifest.actions.map(action => action.kind)).toEqual(['read', 'add', 'move', 'edit', 'delete']);
  expect(manifest.actions.find(item => item.kind === 'move')?.params).toEqual(['id', 'column']);
});

it('keeps one immutable board through agent and view calls', () => {
  const start = plugin.invoke({ id: 'kanban', state: null, request: { kind: 'read' } });
  expect(start).toEqual(plugin.initial());
  const added = plugin.invoke({ id: manifest.id, state: start, request: { kind: 'add', title: '  Ship  ' } });
  const card = added.cards.at(-1)!;
  expect(card).toMatchObject({ title: 'Ship', column: 'todo' });
  expect(start).toEqual(plugin.initial());
  const moved = plugin.reduce(added, { kind: 'move', id: card.id, column: 'doing' });
  const edited = plugin.invoke({ id: manifest.id, state: moved, request: { kind: 'edit', id: card.id, title: 'Polish' } });
  expect(edited.cards.at(-1)).toEqual({ id: card.id, column: 'doing', title: 'Polish' });
  const deleted = plugin.reduce(edited, { kind: 'delete', id: card.id });
  expect(deleted).toEqual({ revision: 4, cards: start.cards });
  expect(plugin.worker(deleted, { kind: 'read' })).toBe(deleted);
  expect(() => plugin.worker(deleted, { kind: 'delete', id: card.id })).toThrow(/no longer exists/);
});

it('checks closed payloads, size limits and choices at the worker boundary', () => {
  const initial = plugin.initial();
  expect(isBoard({ ...initial, revision: 1.5 })).toBe(false);
  expect(isBoard({ ...initial, revision: -1 })).toBe(false);
  expect(isBoard({ ...initial, cards: Array(maxCards + 1).fill(initial.cards[0]) })).toBe(false);
  expect(isAction({ kind: 'add', title: '🌍'.repeat(maxTitleLength) })).toBe(true);
  for (const request of [
    { kind: 'add', title: 'x'.repeat(maxTitleLength + 1) },
    { kind: 'add', title: '   ' },
    { kind: 'move', id: 'a', column: 'archive' },
    { kind: 'read', project: 'other' },
    { kind: 'edit', id: '../../', title: 'Restricted' },
  ]) {
    expect(() => plugin.invoke({ id: manifest.id, state: initial, request })).toThrow(/Invalid/);
  }
  expect(() => plugin.worker({ revision: 0, cards: [initial.cards[0], initial.cards[0]] }, { kind: 'read' })).toThrow(/unique/);
});

it('runs the distributed backend without Node imports', () => {
  const pkg = JSON.parse(readFileSync(new URL('./kanban.visplugin', import.meta.url), 'utf8'));
  expect(pkg.manifest).toEqual(manifest);
  const invoke = (input: KanbanInvocation) => runInNewContext(pkg.backend + '\ninvoke(input)', { input });
  const read: KanbanInvocation = { id: manifest.id, state: null, request: { kind: 'read' } };
  expect(invoke(read)).toEqual(plugin.initial());
  expect(invoke({ ...read, request: { kind: 'add', title: 'Ship' } }).revision).toBe(1);
});
