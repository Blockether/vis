import { runInNewContext } from 'node:vm';
import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import type { PluginPackage } from 'vis-sdk-ts/contract';
import { isAction, isBoard, isInvocation, manifest, maxCards, maxTitleLength, type KanbanInvocation } from './contract';
import server, { initial, reduce } from './server';
import worker from './worker';
import metadata from './plugin.json';

const read: KanbanInvocation = { id: manifest.id, state: null, request: { kind: 'read' } };

it('keeps the installed manifest and the agent symbols in step', () => {
  expect(metadata).toEqual(manifest);
  expect(manifest.actions.map(action => action.kind)).toEqual(['read', 'add', 'move', 'edit', 'delete']);
  expect(manifest.actions.find(item => item.kind === 'move')?.params).toEqual(['id', 'column']);
});

it('keeps one immutable board through agent and view calls', async () => {
  const start = await server(read);
  expect(start).toEqual(initial());
  const added = await server({ ...read, state: start, request: { kind: 'add', title: '  Ship  ' } });
  const card = added.cards.at(-1)!;
  expect(card).toMatchObject({ title: 'Ship', column: 'todo' });
  expect(start).toEqual(initial());
  const moved = reduce(added, { kind: 'move', id: card.id, column: 'doing' });
  const edited = await server({ ...read, state: moved, request: { kind: 'edit', id: card.id, title: 'Polish' } });
  expect(edited.cards.at(-1)).toEqual({ id: card.id, column: 'doing', title: 'Polish' });
  const deleted = reduce(edited, { kind: 'delete', id: card.id });
  expect(deleted).toEqual({ revision: 4, cards: start.cards });
  expect(await server({ ...read, state: deleted })).toBe(deleted);
  await expect(server({ ...read, state: deleted, request: { kind: 'delete', id: card.id } })).rejects.toThrow(/no longer exists/);
});

it('checks closed payloads, size limits and choices at both boundaries', async () => {
  const state = initial();
  expect(isBoard({ ...state, revision: 1.5 })).toBe(false);
  expect(isBoard({ ...state, revision: -1 })).toBe(false);
  expect(isBoard({ ...state, cards: Array(maxCards + 1).fill(state.cards[0]) })).toBe(false);
  expect(isAction({ kind: 'add', title: '🌍'.repeat(maxTitleLength) })).toBe(true);
  for (const request of [
    { kind: 'add', title: 'x'.repeat(maxTitleLength + 1) },
    { kind: 'add', title: '   ' },
    { kind: 'move', id: 'a', column: 'archive' },
    { kind: 'read', project: 'other' },
    { kind: 'edit', id: '../../', title: 'Restricted' },
  ]) {
    await expect(server({ ...read, state, request })).rejects.toThrow(/Invalid/);
    await expect(worker({ ...read, state, request })).rejects.toThrow(/Invalid/);
  }
  await expect(server({ ...read, state: { revision: 0, cards: [state.cards[0], state.cards[0]] } })).rejects.toThrow(/unique/);
});

it('accepts a bounded optional session id without allowing arbitrary invocation fields', () => {
  expect(isInvocation(read)).toBe(true);
  expect(isInvocation({ ...read, sid: 'a'.repeat(128) })).toBe(true);
  for (const fields of [{ sid: '' }, { sid: null }, { sid: 5 }, { sid: 'a'.repeat(129) }, { other: true }]) {
    expect(isInvocation({ ...read, ...fields })).toBe(false);
  }
});

it('runs independent server and session bundles without Node imports', async () => {
  const pkg: PluginPackage = JSON.parse(readFileSync(new URL('./kanban.visplugin', import.meta.url), 'utf8'));
  expect(pkg.manifest).toEqual(manifest);
  if (!pkg.worker) throw Error('Missing worker.');
  const invoke = (program: string, input: KanbanInvocation) => runInNewContext(program + '\ninvoke(input)', { input });
  const state = await invoke(pkg.backend, read);
  expect(state).toEqual(initial());
  const input = { ...read, state, sid: 'session' };
  const request = { kind: 'add', title: 'Ship' } as const;
  expect(await invoke(pkg.worker, input)).toEqual({ kind: 'reply', result: state });
  expect(await invoke(pkg.worker, { ...input, request })).toEqual({ kind: 'dispatch', action: request });
  expect(await invoke(pkg.backend, { ...input, request })).toEqual(reduce(initial(), request));
});
