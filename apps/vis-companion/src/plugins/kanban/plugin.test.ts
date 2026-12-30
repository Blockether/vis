import { spawnSync } from 'node:child_process';
import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { parsePluginCall, pluginExtensions } from '../symbols.generated';
import { isAction, isBoard, isPlugin, manifest, maxCards, maxTitleLength, type KanbanInvocation } from './contract';
import { plugin } from './plugin';
import metadata from './plugin.json';

it('keeps the installed manifest and the agent symbols in step', () => {
  expect(metadata).toEqual(manifest);
  expect(isPlugin(metadata)).toBe(true);
  const extension = pluginExtensions(manifest.id).extensions.find(extension => extension.name === manifest.id)!;
  expect(extension.symbols.map(symbol => symbol.name)).toEqual(manifest.actions.map(action => manifest.id + '.' + action));
  expect(extension.symbols.map(symbol => symbol.tag)).toEqual(['observation', 'mutation', 'mutation', 'mutation', 'mutation']);
});

it('keeps one immutable board through agent and view calls', () => {
  const start = plugin.invoke({ id: 'kanban', state: null, request: { kind: 'read' } });
  expect(start).toEqual(plugin.initial());
  const call = parsePluginCall(manifest.id, { id: 'call', name: 'kanban.add', args: [], kwargs: { title: '  Ship  ' } });
  const added = plugin.invoke({ ...call, state: start });
  const card = added.cards.at(-1)!;
  expect(card).toMatchObject({ title: 'Ship', column: 'todo' });
  expect(start).toEqual(plugin.initial());
  const moved = plugin.reduce(added, { kind: 'move', id: card.id, column: 'doing' });
  const rename = parsePluginCall(manifest.id, { id: 'call', name: 'kanban.edit', args: [card.id], kwargs: { title: 'Polish' } });
  const edited = plugin.invoke({ ...rename, state: moved });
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

it('rejects repeated, unknown and invalid agent arguments', () => {
  const move = { id: 'a', name: 'kanban.move', args: ['task-1'], kwargs: { column: 'doing' } };
  expect(parsePluginCall(manifest.id, move)).toEqual({ id: 'kanban', request: { kind: 'move', id: 'task-1', column: 'doing' } });
  expect(() => parsePluginCall(manifest.id, { ...move, kwargs: { id: 'other' } })).toThrow(/argument/);
  expect(() => parsePluginCall(manifest.id, { ...move, kwargs: { column: 'later' } })).toThrow(/Invalid/);
  expect(() => parsePluginCall(manifest.id, { ...move, name: 'kanban.clear' })).toThrow(/Invalid/);
});

it('runs the shipped bundle in one Node process with JSON over stdio', () => {
  const code = readFileSync(new URL('../runner.generated.mjs', import.meta.url), 'utf8');
  const invoke = (input: string) => spawnSync(process.execPath, ['--input-type=module', '--eval', code], {
    input, encoding: 'utf8', timeout: 5000,
  });
  const request: KanbanInvocation = { id: manifest.id, state: null, request: { kind: 'read' } };
  const read = invoke(JSON.stringify(request));
  expect(read.status).toBe(0);
  expect(JSON.parse(read.stdout)).toEqual(plugin.initial());
  const denied = invoke(JSON.stringify({ ...request, id: './kanban' }));
  expect(denied.status).not.toBe(0);
  expect(denied.stdout).toBe('');
});
