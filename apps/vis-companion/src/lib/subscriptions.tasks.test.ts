/** @vitest-environment jsdom */
import { expect, it, vi } from 'vitest';
import taskFixture from '../../../../contract/fixtures/task.json';
import { attachTransport } from './attach-test-fixture';
import { SessionSubscriptionHub } from './subscriptions';
import type { SseEvent } from './types';
import type { Task } from './wire.generated';
import { sseEvent } from '../test-events';

it('keeps background tasks across turns, ignores old task frames and removes only the ended task', async () => {
  const relay = attachTransport({}, { autoAttach: true });
  const hub = new SessionSubscriptionHub(relay.client);
  const sid = 'lead';
  const row = { ...taskFixture, id: 't1', session_id: sid, state: 'running', detached: false } as Task;
  const other = { ...row, id: 't2' };
  const push = (event: SseEvent) => relay.streams[0].emit({ ...event, session_id: sid });
  try {
    hub.subscribeSession(sid, () => {});
    await vi.waitFor(() => expect(relay.control).toHaveBeenCalledOnce());
    push(sseEvent('task.started', { seq: 9, task: { ...row, id: 't-old' } }));
    push(sseEvent('turn.started', { seq: 11 }));
    push(sseEvent('task.updated', { seq: 12, task: { ...row, cancel_reason: 'person' } }));
    push(sseEvent('session.detail', { attach_id: 1, tasks_seq: 10, tasks: [row, other] }));
    expect(hub.tasks(sid)?.map(({ id, cancel_reason }) => [id, cancel_reason])).toEqual([['t1', 'person'], ['t2', undefined]]);
    push(sseEvent('task.ended', { seq: 13, task: { ...row, state: 'cancelled' } }));
    push(sseEvent('task.updated', { seq: 12, task: row }));
    expect(hub.tasks(sid)?.map(({ id }) => id)).toEqual(['t2']);
    push(sseEvent('session.deleted'));
    push(sseEvent('task.started', { seq: 15, task: row }));
    expect(hub.tasks(sid)).toBeUndefined();
  } finally {
    hub.dispose();
  }
});
