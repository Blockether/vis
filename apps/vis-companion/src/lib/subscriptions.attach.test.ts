// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient, GatewayError, onSettingsChanged } from './gateway';
import { attached, attachTransport } from './attach-test-fixture';
import { SessionSubscriptionHub } from './subscriptions';
import type { SseEvent } from './types';

let hub: SessionSubscriptionHub | undefined;
afterEach(() => { hub?.dispose(); vi.useRealTimers(); });

const live = (sid: string, seq: number): SseEvent => ({ type: 'turn.started', session_id: sid, seq });

it('takes only the current attach and detail, then takes each newer frame once', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const notes = vi.fn();
  hub.subscribeOpenSession('a', notes);
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  const stream = t.streams[0];
  expect(t.control).toHaveBeenCalledWith(stream.ready.stream_id, { attach: [{ session_id: 'a', attach_id: 1 }], detach: [] }, expect.any(AbortSignal));
  stream.emit(live('a', 5));
  stream.emit(attached('a', { attach_id: 2, seq: 10 }));
  stream.emit({ type: 'session.detail', session_id: 'a', attach_id: 1 });
  expect(notes).not.toHaveBeenCalled();
  const snapshot = attached('a', { seq: 5 });
  stream.emit(snapshot);
  stream.emit(attached('a', { seq: 99 }));
  stream.emit(live('a', 5));
  stream.emit(live('a', 6));
  stream.emit(live('a', 6));
  stream.emit({ type: 'session.detail', session_id: 'a', attach_id: 2 });
  const detail = { type: 'session.detail', session_id: 'a', attach_id: 1 };
  stream.emit(detail);
  expect(notes.mock.calls).toEqual([[snapshot], [live('a', 6)], [detail]]);
});

it('replaces an attach at capacity without changing its sibling or the stream', async () => {
  const t = attachTransport({}, { maxSessions: 2 });
  hub = new SessionSubscriptionHub(t.client);
  const sibling = vi.fn();
  hub.subscribeSession('sibling', sibling);
  const open = hub.subscribeOpenSession('first', vi.fn());
  hub.setOpenSession('first');
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  expect(t.control.mock.calls[0][1].attach).toEqual([{ session_id: 'first', attach_id: 1 }, { session_id: 'sibling', attach_id: 2 }]);
  const stream = t.streams[0];
  stream.emit(attached('first'));
  stream.emit(attached('sibling', { attach_id: 2, seq: 2 }));
  stream.emit(live('sibling', 3));
  open();
  const again = vi.fn();
  hub.subscribeOpenSession('first', again);
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(2));
  expect(t.control.mock.calls[1][1]).toEqual({ detach: [], attach: [{ session_id: 'first', attach_id: 3 }] });
  stream.emit(attached('first'));
  stream.emit(live('first', 4));
  expect(again).not.toHaveBeenCalled();
  stream.emit(attached('first', { attach_id: 3 }));
  stream.emit(live('sibling', 4));
  expect(again).toHaveBeenCalledTimes(1);
  expect(sibling.mock.calls.map(([event]) => [event.type, event.seq])).toEqual([['session.attached', 2], ['turn.started', 3], ['turn.started', 4]]);
  expect(t.streams).toHaveLength(1);
  expect(stream.stop).not.toHaveBeenCalled();
});

it('resumes complete state and consumes missed events before installing the snapshot', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  const fleet = vi.fn();
  hub.subscribeFleet(fleet);
  hub.subscribeOpenSession('ours', seen);
  hub.setOpenSession('ours');
  hub.subscribeSession('incomplete', vi.fn());
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  const stream = t.streams[0];
  expect(t.streams).toHaveLength(1);
  expect(stream.stop).not.toHaveBeenCalled();
  stream.emit(attached('ours', { seq: 10 }));
  const notice = { type: 'notification', session_id: 'ours', seq: 11, text: 'Once' };
  stream.emit(notice);
  stream.emit(notice);
  stream.emit({ type: 'session.status', scope: 'fleet', session_id: 'ours', seq: 90 });
  stream.lose();
  stream.emit(live('ours', 12));
  stream.open();
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(2));
  expect(t.control.mock.calls[1][1].attach).toEqual([
    { session_id: 'ours', attach_id: 1, after: 11, epoch: 'epoch-1' },
    { session_id: 'incomplete', attach_id: 2 },
  ]);
  const finished = { type: 'turn.completed', session_id: 'ours', seq: 12, turn_id: 'old' };
  const resume = attached('ours', { reset: false, seq: 12, missed: [finished] });
  stream.emit(resume);
  stream.emit(finished);
  stream.emit(live('ours', 13));
  expect(seen.mock.calls.map(([e]) => e)).toEqual([attached('ours', { seq: 10 }), notice, finished, resume, live('ours', 13)]);
  expect(fleet.mock.calls.map(([e]) => e.type)).toEqual(['stream.ready', 'session.status', 'stream.ready']);
  expect(t.streams).toHaveLength(1);
  stream.lose();
  stream.open('new-epoch');
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(3));
  expect(t.control.mock.calls[2][1].attach[0]).toMatchObject({ after: 13, epoch: 'epoch-1' });
  const reset = attached('ours', { epoch: 'new-epoch', seq: 2 });
  stream.emit(reset);
  stream.emit(live('ours', 3));
  expect(seen.mock.calls.slice(-2)).toEqual([[reset], [live('ours', 3)]]);
});

it('reattaches a pane shown again before its mounted sibling', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  hub.subscribeOpenSession('parent', vi.fn());
  hub.subscribeOpenSession('child', vi.fn());
  hub.setOpenSession('child');
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  const stream = t.streams[0];
  stream.emit(attached('child', { attach_id: 1, seq: 4 }));
  stream.emit(attached('parent', { attach_id: 2, seq: 8 }));
  hub.setOpenSession('parent');
  await Promise.resolve();
  expect(t.control).toHaveBeenCalledOnce();
  stream.lose();
  stream.open();
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(2));
  expect(t.control.mock.calls[1][1].attach).toEqual([
    { session_id: 'parent', attach_id: 1, after: 8, epoch: 'epoch-1' },
    { session_id: 'child', attach_id: 2, after: 4, epoch: 'epoch-1' },
  ]);
});

it('keeps seven recent sessions, expires them, and keeps mounted consumers', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  hub = new SessionSubscriptionHub(t.client);
  hub.subscribeOpenSession('open', vi.fn());
  hub.subscribeTeam('mounted', vi.fn());
  for (let n = 0; n < 10; n++) {
    hub.subscribeSession(`recent-${n}`, vi.fn())();
    await vi.advanceTimersByTimeAsync(0);
  }
  expect(t.control.mock.calls.flatMap(([, body]) => body.detach)).toEqual(['recent-0', 'recent-1', 'recent-2']);
  await vi.advanceTimersByTimeAsync(300_000);
  expect(t.control.mock.calls.flatMap(([, body]) => body.detach).sort()).toEqual(Array.from({ length: 10 }, (_, n) => `recent-${n}`));
  expect(t.streams).toHaveLength(1);
  expect(t.streams[0].stop).not.toHaveBeenCalled();
});

it('refreshes settings and providers on the shared fleet feed', () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  hub.subscribeFleet(seen);
  t.streams[0].emit({ type: 'settings.changed', scope: 'fleet' });
  t.streams[0].emit({ type: 'extensions.reloaded', scope: 'fleet', reload_id: 'r1' });
  expect(t.methods.settingsChanged).toHaveBeenCalledOnce();
  expect(t.methods.extensionsReloaded).toHaveBeenCalledWith('r1');
  expect(seen.mock.calls.map(([e]) => e.type)).toEqual(['stream.ready', 'settings.changed', 'extensions.reloaded']);
});


it('opens a new stream when a control names a closed stream', async () => {
  const t = attachTransport({}, { autoAttach: true });
  t.control.mockRejectedValueOnce(new GatewayError(404, 'Attach HTTP 404'));
  hub = new SessionSubscriptionHub(t.client);
  const notes = vi.fn();
  hub.subscribeOpenSession('a', notes);
  await vi.waitFor(() => expect(notes).toHaveBeenCalledOnce());
  expect(t.streams).toHaveLength(2);
  expect(t.streams[0].stop).toHaveBeenCalledOnce();
  expect(t.control.mock.calls[1][1].attach).toEqual([{ session_id: 'a', attach_id: 1 }]);
});

it('retires a missing session without closing the transport', async () => {
  const t = attachTransport();
  t.control.mockResolvedValueOnce({ detached: [], attached: [], missing: ['gone'] });
  hub = new SessionSubscriptionHub(t.client);
  const notes = vi.fn();
  hub.subscribeFleet(vi.fn());
  hub.subscribeOpenSession('gone', notes);
  await vi.waitFor(() => expect(notes).toHaveBeenCalledWith({ type: 'session.deleted', session_id: 'gone' }));
  expect(t.streams).toHaveLength(1);
  expect(t.streams[0].stop).not.toHaveBeenCalled();
});

it('keeps a fleet stream only while it has a consumer', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  hub = new SessionSubscriptionHub(t.client);
  const state = vi.fn();
  const first = vi.fn();
  const second = vi.fn();
  hub.subscribeFleetState(state);
  expect(t.streams).toHaveLength(0);
  const offFirst = hub.subscribeFleet(first);
  const offSecond = hub.subscribeFleet(second);
  const stream = t.streams[0];
  const frame = { type: 'session.status', scope: 'fleet', session_id: 'a', seq: 4 };
  stream.emit(frame);
  expect(first).toHaveBeenLastCalledWith(frame);
  expect(second).toHaveBeenLastCalledWith(frame);
  offFirst();
  expect(stream.stop).not.toHaveBeenCalled();
  offSecond();
  expect(stream.stop).toHaveBeenCalledOnce();
  await vi.advanceTimersByTimeAsync(10_000);
  expect(t.streams).toHaveLength(1);
  expect(state.mock.calls).toEqual([[false], [true], [false]]);

  const off = hub.subscribeSession('a', vi.fn());
  await vi.advanceTimersByTimeAsync(0);
  off();
  await vi.advanceTimersByTimeAsync(290_000);
  expect(t.streams[1].stop).not.toHaveBeenCalled();
  await vi.advanceTimersByTimeAsync(10_000);
  expect(t.streams[1].stop).toHaveBeenCalledOnce();
  expect(t.streams).toHaveLength(2);
});

it('takes a cold snapshot on a new screen without repeating a notice', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  const off = hub.subscribeOpenSession('ours', seen);
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  const stream = t.streams[0];
  const snapshot = attached('ours', { seq: 10 });
  stream.emit(snapshot);
  const notice = { type: 'notification', session_id: 'ours', seq: 11, text: 'Once' };
  stream.emit(notice);
  stream.emit(notice);
  expect(seen.mock.calls).toEqual([[snapshot], [notice]]);
  off();

  const again = vi.fn();
  hub.subscribeOpenSession('ours', again);
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(2));
  expect(t.control.mock.calls[1][1].attach).toEqual([{ session_id: 'ours', attach_id: 2 }]);
  const cold = attached('ours', { attach_id: 2, seq: 11 });
  stream.emit(cold);
  stream.emit(notice);
  expect(again.mock.calls).toEqual([[cold]]);
});

it('does not resume a cursor across a new hub', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  hub.subscribeOpenSession('a', vi.fn());
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  t.streams[0].emit(attached('a', { seq: 40 }));
  hub.dispose();

  hub = new SessionSubscriptionHub(t.client);
  hub.subscribeOpenSession('a', vi.fn());
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(2));
  expect(t.control.mock.calls[1][1].attach).toEqual([{ session_id: 'a', attach_id: 1 }]);
});

it('redelivers a frame after its listener fails', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  hub.subscribeOpenSession('s', seen);
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  const stream = t.streams[0];
  stream.emit(attached('s', { seq: 8 }));
  seen.mockImplementationOnce(() => { throw new Error('Listener failed'); });
  const attempted = live('s', 9);
  expect(() => stream.emit(attempted)).toThrow('Listener failed');
  stream.lose();
  stream.open();
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(2));
  expect(t.control.mock.calls[1][1].attach).toEqual([{ session_id: 's', attach_id: 1, epoch: 'epoch-1', after: 8 }]);
  const resumed = attached('s', { seq: 9, reset: false, missed: [attempted] });
  stream.emit(resumed);
  stream.emit(attempted);
  expect(seen.mock.calls.slice(1)).toEqual([[attempted], [attempted], [resumed]]);
});

it('reads providers after a reload on a session attach', async () => {
  const t = attachTransport({}, { autoAttach: true });
  hub = new SessionSubscriptionHub(t.client);
  hub.subscribeSession('a', vi.fn());
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  t.streams[0].emit({ type: 'extensions.reloaded', session_id: 'a', seq: 1, reload_id: 'r2' });
  expect(t.methods.extensionsReloaded).toHaveBeenCalledExactlyOnceWith('r2');
});

it('delivers a settings notice to each open view of the same gateway', () => {
  const client = new GatewayClient({ url: 'https://settings-notice.example.com' });
  const t = attachTransport({ settingsChanged: client.settingsChanged.bind(client) });
  hub = new SessionSubscriptionHub(t.client);
  const first = vi.fn();
  const second = vi.fn();
  const other = vi.fn();
  const offFirst = onSettingsChanged(client.base, first);
  const offSecond = onSettingsChanged(client.base, second);
  const offOther = onSettingsChanged('https://other-settings.example.com', other);
  try {
    hub.subscribeFleet(vi.fn());
    const notice = { type: 'settings.changed', scope: 'fleet' };
    t.streams[0].emit(notice);
    offFirst();
    t.streams[0].emit(notice);
    expect(first).toHaveBeenCalledOnce();
    expect(second).toHaveBeenCalledTimes(2);
    expect(other).not.toHaveBeenCalled();
  } finally {
    offFirst();
    offSecond();
    offOther();
  }
});
