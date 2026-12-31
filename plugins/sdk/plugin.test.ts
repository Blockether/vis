import { expect, it } from 'vitest';
import { defineServer, defineWorker } from 'vis-sdk-ts/plugin';
import { isAction, isBoard, isInvocation, manifest, type KanbanInvocation } from '../kanban/contract';

const read: KanbanInvocation = { id: manifest.id, state: null, sid: 'session', request: { kind: 'read' } };

it('awaits initial state and checks the result of an asynchronous server', async () => {
  const invoke = defineServer({
    isInvocation, isState: isBoard,
    initial: async () => ({ revision: 0, cards: [] }),
    async handle(state, request, sid) {
      expect(sid).toBe('session');
      await Promise.resolve();
      return request.kind === 'read' ? state : { ...state, revision: -1 };
    },
  });
  expect(await invoke(read)).toEqual({ revision: 0, cards: [] });
  await expect(invoke({ ...read, request: { kind: 'add', title: 'Ship' } })).rejects.toThrow(/response/);
});

it('allows a session reply for a write without sending an action to the server', async () => {
  const invoke = defineWorker({
    isInvocation, isAction,
    async handle({ sid }) {
      return { kind: 'reply', result: { enabled: true, session: sid ?? null } };
    },
  });
  expect(await invoke({ ...read, request: { kind: 'add', title: 'Ship' } }))
    .toEqual({ kind: 'reply', result: { enabled: true, session: 'session' } });
});

it('blocks escalation, mismatched writes and malformed actions after the worker finishes', async () => {
  const invoke = defineWorker({
    isInvocation, isAction,
    handle({ request }) {
      return { kind: 'dispatch', action: { kind: 'add' as const, title: request.kind === 'add' ? '' : 'Ship' } };
    },
  });
  await expect(invoke(read)).rejects.toThrow(/worker response/);
  await expect(invoke({ ...read, request: { kind: 'delete', id: 'one' } })).rejects.toThrow(/worker response/);
  await expect(invoke({ ...read, request: { kind: 'add', title: 'Ship' } })).rejects.toThrow(/worker response/);
});

it('checks the original kind when an asynchronous handler reassigns its request', async () => {
  const invoke = defineWorker({
    isInvocation, isAction,
    async handle(input) {
      input.request = { kind: 'delete', id: 'one' };
      return { kind: 'dispatch', action: input.request };
    },
  });
  await expect(invoke({ ...read })).rejects.toThrow(/worker response/);
});

it('passes the gateway request function only to the server handler', async () => {
  const invoke = defineServer({
    isInvocation, isState: isBoard,
    initial: () => ({ revision: 0, cards: [] }),
    async handle(state, _request, _sid, network) {
      const response = await network({ title: 'Ship' });
      return { ...state, revision: response.status };
    },
  });
  const result = await invoke({ ...read, request: { kind: 'add', title: 'Ship' } }, async body => {
    expect(body).toEqual({ title: 'Ship' });
    return { status: 201, body: null };
  });
  expect(result.revision).toBe(201);
});
