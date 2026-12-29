// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient, GatewayError, onSettingsChanged } from './gateway';
import { attached, attachTransport } from './attach-test-fixture';
import { SessionTranscript } from './session-transcript';
import { SessionSubscriptionHub } from './subscriptions';
import type { SseEvent } from './types';
import { sseEvent } from '../test-events';

let hub: SessionSubscriptionHub | undefined;
afterEach(() => { hub?.dispose(); vi.useRealTimers(); });

const live = (sid: string, seq: number): SseEvent => sseEvent('turn.started', { session_id: sid, seq });

it('keeps a suggestion for the last completed turn while another session is open', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const leave = hub.subscribeOpenSession('a', vi.fn());
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  const stream = t.streams[0];
  stream.emit(attached('a', { seq: 1 }));
  leave();
  hub.subscribeOpenSession('b', vi.fn());
  stream.emit(sseEvent('turn.completed', { session_id: 'a', turn_id: 't', seq: 2 }));
  const hint = sseEvent('session.prompt_suggested', { session_id: 'a', turn_id: 't', text: 'Run tests' });
  stream.emit({ ...hint, seq: 3 });
  expect(hub.promptSuggestion('b')).toBeUndefined();
  hub.subscribeOpenSession('a', vi.fn());
  expect(hub.promptSuggestion('a')).toMatchObject({ text: 'Run tests' });
  stream.emit(live('a', 4));
  stream.emit({ ...hint, seq: 5 });
  expect(hub.promptSuggestion('a')).toBeUndefined();
});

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
  stream.emit(sseEvent('session.detail', { session_id: 'a', attach_id: 1 }));
  expect(notes).not.toHaveBeenCalled();
  const snapshot = attached('a', { seq: 5 });
  stream.emit(snapshot);
  stream.emit(attached('a', { seq: 99 }));
  stream.emit(live('a', 5));
  stream.emit(live('a', 6));
  stream.emit(live('a', 6));
  stream.emit(sseEvent('session.detail', { session_id: 'a', attach_id: 2 }));
  const detail = sseEvent('session.detail', { session_id: 'a', attach_id: 1 });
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
  expect(again.mock.calls).toEqual([[live('first', 4)]]);
  const replacement = attached('first', { attach_id: 3, seq: 4 });
  stream.emit(replacement);
  stream.emit(live('sibling', 4));
  expect(again.mock.calls).toEqual([[live('first', 4)], [replacement]]);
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
  const notice = sseEvent('notification', { session_id: 'ours', seq: 11, text: 'Once' });
  stream.emit(notice);
  stream.emit(notice);
  stream.emit(sseEvent('session.status', { scope: 'fleet', session_id: 'ours', seq: 90 }));
  stream.lose();
  stream.emit(live('ours', 12));
  stream.open();
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(2));
  expect(t.control.mock.calls[1][1].attach).toEqual([
    { session_id: 'ours', attach_id: 1, after: 11, epoch: 'epoch-1' },
    { session_id: 'incomplete', attach_id: 2 },
  ]);
  const finished = sseEvent('turn.completed', { session_id: 'ours', seq: 12, turn_id: 'old' });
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
  t.streams[0].emit(sseEvent('settings.changed', { scope: 'fleet' }));
  t.streams[0].emit(sseEvent('extensions.reloaded', { scope: 'fleet', reload_id: 'r1' }));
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
  const frame = sseEvent('session.status', { scope: 'fleet', session_id: 'a', seq: 4 });
  stream.emit(frame);
  expect(first).toHaveBeenLastCalledWith(frame);
  expect(second).toHaveBeenLastCalledWith(frame);
  offFirst();
  expect(stream.stop).not.toHaveBeenCalled();
  offSecond();
  expect(stream.stop).not.toHaveBeenCalled();
  await Promise.resolve();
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
  const notice = sseEvent('notification', { session_id: 'ours', seq: 11, text: 'Once' });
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
  t.streams[0].emit(sseEvent('extensions.reloaded', { session_id: 'a', seq: 1, reload_id: 'r2' }));
  expect(t.methods.extensionsReloaded).toHaveBeenCalledExactlyOnceWith('r2', 'a');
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
    const notice = sseEvent('settings.changed', { scope: 'fleet' });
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


it.each([true, false])('keeps one refresh behind a pending attach, with a snapshot: %s', async (hasSnapshot) => {
  vi.useFakeTimers();
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  hub.subscribeOpenSession('a', seen);
  await vi.advanceTimersByTimeAsync(0);
  const stream = t.streams[0];
  stream.emit(attached('a', { seq: 8 }));
  hub.refreshSession('a', { resume: true });
  await vi.advanceTimersByTimeAsync(0);
  expect(t.control).toHaveBeenCalledTimes(2);
  hub.refreshSession('a', { resume: true });
  hub.refreshSession('a', { resume: true });
  if (hasSnapshot) stream.emit(attached('a', { attach_id: 2, seq: 9, reset: false }));
  await vi.advanceTimersByTimeAsync(hasSnapshot ? 0 : 4_000);
  expect(t.control).toHaveBeenCalledTimes(3);
  expect(t.control.mock.calls[2][1].attach).toEqual([{ session_id: 'a', attach_id: 3, after: hasSnapshot ? 9 : 8, epoch: 'epoch-1' }]);
  const current = attached('a', { attach_id: 3, seq: 10, reset: false });
  stream.emit(attached('a', { attach_id: 2, seq: 9, reset: false }));
  stream.emit(current);
  await vi.advanceTimersByTimeAsync(10_000);
  expect(seen).toHaveBeenLastCalledWith(current);
  expect(t.control).toHaveBeenCalledTimes(3);
  expect(t.streams).toHaveLength(1);
  expect(stream.stop).not.toHaveBeenCalled();
});

it('keeps the fleet stream across a same-turn consumer handoff', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const state = vi.fn();
  hub.subscribeFleetState(state);
  const off = hub.subscribeFleet(vi.fn());
  off();
  hub.subscribeFleet(vi.fn());
  await Promise.resolve();
  expect(t.streams).toHaveLength(1);
  expect(t.streams[0].stop).not.toHaveBeenCalled();
  expect(state.mock.calls).toEqual([[false], [true]]);
  hub.dispose();
  expect(t.streams[0].stop).toHaveBeenCalledOnce();
});

it('checks receipt proof again before sending a control', async () => {
  vi.useFakeTimers();
  const t = attachTransport();
  const h = hub = new SessionSubscriptionHub(t.client);
  h.subscribeOpenSession('a', vi.fn());
  await vi.advanceTimersByTimeAsync(0);
  const stream = t.streams[0];
  stream.emit(attached('a', { seq: 1 }));
  const accepted = h.recovery('a')!.beginSubmit();
  accepted('turn-a');
  let finish: () => void = () => {};
  t.control.mockImplementation((_id, body) => new Promise((resolve) => {
    finish = () => resolve({ attached: body.attach, detached: [], missing: [] });
  }));
  h.subscribeSession('b', vi.fn());
  await vi.advanceTimersByTimeAsync(16_000);
  expect(t.control).toHaveBeenCalledTimes(3);
  stream.emit(sseEvent('turn.started', { session_id: 'a', turn_id: 'turn-a', seq: 2 }));
  finish();
  await vi.advanceTimersByTimeAsync(0);
  expect(t.control).toHaveBeenCalledTimes(3);
});


it.each(['network error', 'no snapshot'])('keeps old live frames and retries a control with %s', async (failure) => {
  vi.useFakeTimers();
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  hub.subscribeOpenSession('a', seen);
  await vi.advanceTimersByTimeAsync(0);
  const stream = t.streams[0];
  const old = attached('a', { seq: 8 });
  stream.emit(old);
  if (failure === 'network error') t.control.mockRejectedValueOnce(new Error('POST response lost'));
  hub.refreshSession('a', { resume: true });
  await vi.advanceTimersByTimeAsync(0);
  stream.emit(live('a', 9));
  expect(seen).toHaveBeenLastCalledWith(live('a', 9));
  const delay = failure === 'network error' ? 400 : 30_400;
  await vi.advanceTimersByTimeAsync(delay - 1);
  expect(t.control).toHaveBeenCalledTimes(2);
  await vi.advanceTimersByTimeAsync(1);
  expect(t.control.mock.calls[2][1].attach).toEqual([{ session_id: 'a', attach_id: 3, after: 9, epoch: 'epoch-1' }]);
  const detail = sseEvent('session.detail', { session_id: 'a', attach_id: 1 });
  stream.emit(detail);
  const current = attached('a', { attach_id: 3, seq: 9 });
  stream.emit(attached('a', { attach_id: 1, seq: 9 }));
  stream.emit(current);
  stream.emit(detail);
  stream.emit(live('a', 10));
  await vi.advanceTimersByTimeAsync(60_000);
  expect(seen.mock.calls).toEqual([[old], [live('a', 9)], [detail], [current], [live('a', 10)]]);
  expect(t.control).toHaveBeenCalledTimes(3);
  expect(t.streams).toHaveLength(1);
});


const failures = [409, 413, 404, 500, 'lost response', 'no snapshot', 'missing', 401, 426] as const;
type Failure = (typeof failures)[number];
const clean = (failure?: Failure) => failure === 409 || failure === 413;
const access = (failure?: Failure) => failure === 401 || failure === 426;

function orderedGateway(answer: (sid: string) => Failure | undefined) {
  const t = attachTransport();
  const states = new Map<string, { last: number; watches: Map<string, number>; sinks: Set<string> }>();
  const log = new Map<string, SseEvent[]>();
  const violations: number[] = [];
  const stateFor = (id: string) => {
    if (!states.has(id)) states.set(id, { last: 0, watches: new Map(), sinks: new Set() });
    return states.get(id)!;
  };
  const latest = () => t.streams.at(-1)!;
  const emit = (sid: string, seq: number) => {
    const event = live(sid, seq);
    log.set(sid, [...(log.get(sid) ?? []), event]);
    if (stateFor(latest().ready.stream_id).sinks.has(sid)) latest().emit(event);
  };
  t.control.mockImplementation(async (id, body) => {
    const stream = t.streams.find((one) => one.ready.stream_id === id)!;
    const state = stateFor(id);
    const answers = body.attach.map((item) => answer(item.session_id));
    const refusal = answers.find((code) => clean(code) || access(code) || code === 404);
    if (refusal !== undefined) throw new GatewayError(Number(refusal), 'Request refused');
    let last = state.last;
    for (const { session_id, attach_id } of body.attach) {
      if (attach_id <= last && state.watches.get(session_id) !== attach_id) {
        violations.push(attach_id);
        throw new GatewayError(400, 'Old attach ID');
      }
      last = Math.max(last, attach_id);
    }
    state.last = last;
    for (const sid of body.detach) {
      state.watches.delete(sid);
      state.sinks.delete(sid);
    }
    const missing: string[] = [];
    for (const [i, { session_id: sid, attach_id, after, epoch }] of body.attach.entries()) {
      if (state.watches.get(sid) === attach_id) {
        violations.push(attach_id);
        if (!state.sinks.has(sid)) missing.push(sid);
        continue;
      }
      state.watches.set(sid, attach_id);
      state.sinks.delete(sid);
      const failure = answers[i];
      if (failure === 'lost response') throw new Error('HTTP 500 response lost');
      if (failure === 500) throw new GatewayError(failure, 'Watch installation failed');
      if (failure === 'missing') { state.watches.delete(sid); missing.push(sid); continue; }
      state.sinks.add(sid);
      if (failure === 'no snapshot') continue;
      const events = log.get(sid) ?? [];
      const resume = after !== undefined && epoch === stream.ready.epoch;
      stream.emit(attached(sid, { attach_id, reset: !resume,
        seq: events.at(-1)?.seq ?? 0, missed: resume ? events.filter((event) => event.seq! > after) : [] }));
    }
    return { attached: body.attach.filter((item) => !missing.includes(item.session_id)), detached: body.detach, missing };
  });
  return { ...t, emit, violations };
}

const cases = [false, true].flatMap((prior) => failures.flatMap((failure) =>
  ([3, 'never'] as const).map((count) => ({ prior, failure, count }))));

it.each(cases)('recovers after $count failures ($failure, prior: $prior)', async ({ prior, failure, count }) => {
  vi.useFakeTimers();
  let remaining = prior ? 0 : count;
  const t = orderedGateway(() => {
    if (remaining === 'never') return failure;
    if (remaining > 0) { remaining--; return failure; }
  });
  const h = hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  const connected = vi.fn();
  h.subscribeOpenSession('a', seen);
  h.subscribeConnection(connected, 'a');
  await vi.advanceTimersByTimeAsync(0);
  if (prior) {
    expect(connected).toHaveBeenLastCalledWith(true);
    remaining = count;
    h.refreshSession('a', { resume: true });
    await vi.advanceTimersByTimeAsync(0);
  }
  const staysLive = prior && clean(failure);
  expect(connected).toHaveBeenLastCalledWith(staysLive);
  if (staysLive) {
    t.emit('a', 1);
    expect(seen).toHaveBeenLastCalledWith(live('a', 1));
  }
  await vi.advanceTimersByTimeAsync(count === 'never' ? 120_000 : 620_000);
  const posts = t.control.mock.calls.length - Number(prior);
  const opens = t.streams.length;
  if (failure === 'missing') {
    expect(seen.mock.calls.filter(([event]) => event.type === 'session.deleted')).toHaveLength(1);
    expect({ posts, opens }).toEqual({ posts: 1, opens: 1 });
  } else if (access(failure)) {
    expect({ posts, opens }).toEqual({ posts: 1, opens: 1 });
    expect(connected).toHaveBeenLastCalledWith(false);
    if (count !== 'never') {
      remaining = 0;
      h.resync();
      await vi.advanceTimersByTimeAsync(0);
      expect(t.control).toHaveBeenCalledTimes(2 + Number(prior));
      expect(t.streams).toHaveLength(2);
      expect(connected).toHaveBeenLastCalledWith(true);
    }
  } else if (count === 'never') {
    expect({ posts, opens }).toEqual(failure === 'no snapshot' ? { posts: 3, opens: 1 } :
      failure === 404 ? { posts: 27, opens: 27 } : { posts: 27, opens: 1 });
    expect(connected).toHaveBeenLastCalledWith(staysLive);
  } else {
    expect(posts).toBe(count + 1);
    expect(opens).toBe(failure === 404 ? count + 1 : failure === 'no snapshot' ? 1 + Math.floor(count / 3) : 1);
    expect(connected).toHaveBeenLastCalledWith(true);
    t.emit('a', 2);
    expect(seen).toHaveBeenLastCalledWith(live('a', 2));
  }
  expect(t.violations).toEqual([]);
  if (staysLive) expect(connected.mock.calls).toEqual([[false], [true]]);
});

it('separates a failing registration from its live sibling and keeps the sibling cursor', async () => {
  vi.useFakeTimers();
  let fail = false;
  const t = orderedGateway((sid) => fail && sid === 'a' ? 500 : undefined);
  const h = hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  h.subscribeSession('a', vi.fn());
  h.subscribeSession('b', seen);
  h.setOpenSession('a');
  await vi.advanceTimersByTimeAsync(0);
  t.emit('b', 1);
  fail = true;
  h.refreshSession('a', { resume: true });
  h.refreshSession('b', { resume: true });
  await vi.advanceTimersByTimeAsync(0);
  t.emit('b', 2);
  await vi.advanceTimersByTimeAsync(400);
  t.emit('b', 3);
  await vi.advanceTimersByTimeAsync(119_600);
  expect(t.streams).toHaveLength(1);
  const bodies = t.control.mock.calls.slice(1).map(([, body]) => body.attach);
  expect(bodies[0].map((item) => item.session_id)).toEqual(['a', 'b']);
  const sibling = bodies.slice(1).filter((items) => items.some((item) => item.session_id === 'b'));
  expect(sibling).toEqual([[expect.objectContaining({ session_id: 'b', after: 2, epoch: 'epoch-1' })]]);
  expect(bodies.slice(1).every((items) => items.length === 1)).toBe(true);
  expect(seen.mock.calls.flatMap(([event]) => event.type === 'turn.started' ? [event.seq] : [])).toEqual([1, 2, 3]);
  expect(t.violations).toEqual([]);
});

it('uses fresh single IDs after losing the response to a partial batch', async () => {
  vi.useFakeTimers();
  let fail = false;
  const t = orderedGateway((sid) => {
    if (fail && sid === 'a') { fail = false; return 'lost response'; }
  });
  const h = hub = new SessionSubscriptionHub(t.client);
  const a = vi.fn(), b = vi.fn();
  h.subscribeSession('a', a);
  h.setOpenSession('a');
  await vi.advanceTimersByTimeAsync(0);
  fail = true;
  h.refreshSession('a', { resume: true });
  h.subscribeSession('b', b);
  await vi.advanceTimersByTimeAsync(400);
  expect(t.control.mock.calls.map(([, body]) => body.attach.map((item) => item.attach_id))).toEqual([[1], [2, 3], [4], [5]]);
  t.emit('a', 1);
  t.emit('b', 1);
  expect(a).toHaveBeenLastCalledWith(live('a', 1));
  expect(b).toHaveBeenLastCalledWith(live('b', 1));
  expect(t.streams).toHaveLength(1);
  expect(t.violations).toEqual([]);
});

it('keeps its complete cursor through two stream losses during replacement', async () => {
  vi.useFakeTimers();
  const t = attachTransport();
  const h = hub = new SessionSubscriptionHub(t.client);
  h.subscribeSession('a', vi.fn());
  await vi.advanceTimersByTimeAsync(0);
  const stream = t.streams[0];
  stream.emit(attached('a', { seq: 10 }));
  h.refreshSession('a');
  await vi.advanceTimersByTimeAsync(0);
  for (let i = 0; i < 2; i++) {
    stream.lose();
    stream.open();
    await vi.advanceTimersByTimeAsync(0);
    expect(t.control.mock.lastCall?.[1].attach).toEqual([{ session_id: 'a', attach_id: 1, after: 10, epoch: 'epoch-1' }]);
  }
});

it('takes a matching snapshot before the retry sends a new ID', async () => {
  vi.useFakeTimers();
  const t = attachTransport();
  t.control.mockRejectedValueOnce(new Error('Response lost'));
  hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  hub.subscribeOpenSession('a', seen);
  await vi.advanceTimersByTimeAsync(100);
  const snapshot = attached('a', { seq: 11 });
  t.streams[0].emit(snapshot);
  await vi.advanceTimersByTimeAsync(120_000);
  expect(seen).toHaveBeenLastCalledWith(snapshot);
  expect(t.control).toHaveBeenCalledOnce();
});

it('tries an isolated attach even when a detach keeps failing', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  const h = hub = new SessionSubscriptionHub(t.client);
  const connected = vi.fn();
  h.subscribeSession('a', vi.fn());
  h.subscribeConnection(connected, 'a');
  const close = Array.from({ length: 8 }, (_, n) => h.subscribeSession(`cached-${n}`, vi.fn()));
  await vi.advanceTimersByTimeAsync(0);
  const send = t.control.getMockImplementation()!;
  t.control.mockImplementation(async (id, body, signal) => {
    if (body.detach.length) throw new GatewayError(500, 'Detach failed');
    return send(id, body, signal);
  });
  h.refreshSession('a');
  for (const off of close) off();
  await vi.advanceTimersByTimeAsync(2000);
  expect(connected).toHaveBeenLastCalledWith(true);
  expect(t.control.mock.calls.filter(([, body]) => body.detach.length).length).toBeGreaterThan(1);
  expect(t.streams).toHaveLength(1);
});

it('takes a missing result when a refresh was queued during its POST', async () => {
  vi.useFakeTimers();
  const t = attachTransport();
  let reply!: () => void;
  t.control.mockImplementationOnce(() => new Promise((resolve) => {
    reply = () => resolve({ attached: [], detached: [], missing: ['a'] });
  }));
  const h = hub = new SessionSubscriptionHub(t.client);
  const seen = vi.fn();
  h.subscribeSession('a', seen);
  await vi.advanceTimersByTimeAsync(0);
  h.refreshSession('a');
  reply();
  await vi.advanceTimersByTimeAsync(0);
  expect(seen).toHaveBeenLastCalledWith({ type: 'session.deleted', session_id: 'a' });
  expect(t.control).toHaveBeenCalledOnce();
});

it('starts the snapshot deadline streak again after an HTTP failure', async () => {
  vi.useFakeTimers();
  const answers: Failure[] = ['no snapshot', 'no snapshot', 500, 'no snapshot', 'no snapshot'];
  const t = orderedGateway(() => answers.shift());
  const h = hub = new SessionSubscriptionHub(t.client);
  const connected = vi.fn();
  h.subscribeSession('a', vi.fn());
  h.subscribeConnection(connected, 'a');
  await vi.advanceTimersByTimeAsync(450_000);
  expect(t.control).toHaveBeenCalledTimes(6);
  expect(t.streams).toHaveLength(1);
  expect(connected).toHaveBeenLastCalledWith(true);
});

it('tries a refused access again only on a wake or a click', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  t.control.mockRejectedValueOnce(new GatewayError(403, 'Access denied'));
  const h = hub = new SessionSubscriptionHub(t.client);
  h.subscribeSession('a', vi.fn());
  await vi.advanceTimersByTimeAsync(60_000);
  expect(t.control).toHaveBeenCalledOnce();
  // A proxy can refuse once. Without this, no session loaded until the page was loaded again.
  t.control.mockRejectedValueOnce(new GatewayError(403, 'Access denied'));
  window.dispatchEvent(new Event('online'));
  await vi.advanceTimersByTimeAsync(60_000);
  expect(t.control).toHaveBeenCalledTimes(2);
  // A window that stays in front gets no wake.
  h.subscribeOpenSession('b', vi.fn());
  await vi.advanceTimersByTimeAsync(0);
  expect(t.control.mock.lastCall?.[1].attach.map(({ session_id }) => session_id)).toEqual(['b', 'a']);
});

// Regression, user report (paraphrased: a clicked session sometimes does not load): one attach
// request without an answer kept its session silent for 60 s and every other one for 30 s.
it('sends an attach again soon when the first request gets no answer', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  const answer = t.control.getMockImplementation()!;
  const times: number[] = [];
  const start = Date.now();
  t.control.mockImplementation((id, body, signal) => {
    times.push(Date.now() - start);
    return times.length === 1 ? new Promise((_, reject) => {
      signal?.addEventListener('abort', () => reject(new GatewayError(0, 'aborted')));
    }) : answer(id, body, signal);
  });
  const h = hub = new SessionSubscriptionHub(t.client);
  const [first, other] = [vi.fn(), vi.fn()];
  h.subscribeOpenSession('first', first);
  await vi.advanceTimersByTimeAsync(1_000);
  h.subscribeOpenSession('other', other);
  await vi.advanceTimersByTimeAsync(4_400);
  expect(times).toEqual([0, 5_000, 5_400]);
  expect(first).toHaveBeenCalledWith(expect.objectContaining({ type: 'session.attached' }));
  expect(other).toHaveBeenCalledWith(expect.objectContaining({ type: 'session.attached' }));
  expect(t.streams).toHaveLength(1);
});

/** A request on a dead connection. */
const silent = (_id: string, _body: unknown, signal?: AbortSignal) => new Promise<never>((_, reject) => {
  signal?.addEventListener('abort', () => reject(new GatewayError(0, 'aborted')));
});

it('waits for a late snapshot only after the second silent request', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  t.control.mockImplementationOnce(silent).mockImplementationOnce(silent);
  const h = hub = new SessionSubscriptionHub(t.client);
  h.subscribeOpenSession('a', vi.fn());
  // The second request goes out at 5.4 s and gets the old limit of 60 s for its snapshot.
  await vi.advanceTimersByTimeAsync(65_399);
  expect(t.control).toHaveBeenCalledTimes(2);
  await vi.advanceTimersByTimeAsync(1);
  expect(t.control).toHaveBeenCalledTimes(3);
});

it('sends an attach twice only once on a slow link', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  const answer = t.control.getMockImplementation()!;
  t.control.mockImplementation(async (...call) => {
    await new Promise((resolve) => setTimeout(resolve, 6_000));
    return answer(...call);
  });
  const h = hub = new SessionSubscriptionHub(t.client);
  h.subscribeOpenSession('a', vi.fn());
  await vi.advanceTimersByTimeAsync(12_000);
  expect(t.control).toHaveBeenCalledTimes(2);
  const seen = vi.fn();
  h.subscribeOpenSession('b', seen);
  await vi.advanceTimersByTimeAsync(12_000);
  expect(seen).toHaveBeenCalledWith(expect.objectContaining({ type: 'session.attached' }));
  expect(t.control).toHaveBeenCalledTimes(3);
  // A wake takes a new stream on the same link.
  window.dispatchEvent(new Event('online'));
  await vi.advanceTimersByTimeAsync(12_000);
  expect(t.streams).toHaveLength(2);
  expect(t.control).toHaveBeenCalledTimes(4);
});

// A detach has no attach ID, so the gateway takes it also after the next attach of its session.
it.each([2_000, 6_000])('takes a new stream for a session whose detach got no answer (opened after %i ms)', async (after) => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  const h = hub = new SessionSubscriptionHub(t.client);
  const answer = t.control.getMockImplementation()!;
  let isLost = false;
  t.control.mockImplementation((id, body, signal) => {
    if (isLost || body.attach.length) return answer(id, body, signal);
    isLost = true;
    return silent(id, body, signal);
  });
  for (const sid of ['first', '2', '3', '4', '5', '6', '7', '8']) {
    const leave = h.subscribeOpenSession(sid, vi.fn());
    await vi.advanceTimersByTimeAsync(0);
    leave();
  }
  await vi.advanceTimersByTimeAsync(after);
  expect(t.control.mock.lastCall?.[1]).toMatchObject({ attach: [], detach: ['first'] });
  h.subscribeOpenSession('first', vi.fn());
  await vi.advanceTimersByTimeAsync(5_000);
  expect(t.streams).toHaveLength(2);
  expect(t.control.mock.calls.filter(([, body]) => body.attach.some(({ session_id }) => session_id === 'first'))
    .map(([id]) => id)).toEqual(['stream-1', 'stream-2']);
});

it('attaches at once on a new stream after requests without an answer', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  t.control.mockImplementationOnce(silent).mockImplementationOnce(silent);
  const h = hub = new SessionSubscriptionHub(t.client);
  h.subscribeOpenSession('a', vi.fn());
  await vi.advanceTimersByTimeAsync(36_000);
  expect(t.control).toHaveBeenCalledTimes(2);
  window.dispatchEvent(new Event('online'));
  await vi.advanceTimersByTimeAsync(1000);
  expect(t.control).toHaveBeenCalledTimes(3);
});

it('attaches a session at once when its reader opens it again', async () => {
  vi.useFakeTimers();
  const t = attachTransport({}, { autoAttach: true });
  const fail = new GatewayError(500, 'Watch installation failed');
  for (let n = 0; n < 5; n += 1) t.control.mockRejectedValueOnce(fail);
  const h = hub = new SessionSubscriptionHub(t.client);
  const leave = h.subscribeOpenSession('a', vi.fn());
  while (t.control.mock.calls.length < 5) await vi.advanceTimersByTimeAsync(100);
  leave();
  h.subscribeOpenSession('a', vi.fn());
  await vi.advanceTimersByTimeAsync(0);
  expect(t.control).toHaveBeenCalledTimes(6);
});

it.each(['queued row', 'queue cancellation', 'accepted send'] as const)(
  'replays missed frames after a superseded snapshot: %s', async (kind) => {
    vi.useFakeTimers();
    const t = attachTransport();
    const h = hub = new SessionSubscriptionHub(t.client);
    const queue = new Set<string>();
    const applied: number[] = [];
    const connected = vi.fn();
    const queued = sseEvent('turn.queued', { session_id: 'a', turn_id: 'new', seq: 11 });
    const removed = sseEvent('turn.queued.deleted', { session_id: 'a', turn_id: 'old', seq: 11 });
    const first = kind === 'queue cancellation' ? removed : queued;
    const second = { ...queued, turn_id: 'later', seq: 12 };
    h.subscribeOpenSession('a', (e) => {
      if (e.type === 'turn.queued') queue.add(String(e.turn_id));
      else if (e.type === 'turn.queued.deleted') queue.delete(String(e.turn_id));
      else return;
      applied.push(e.seq!);
    });
    h.subscribeConnection(connected, 'a');
    await vi.advanceTimersByTimeAsync(0);
    const stream = t.streams[0];
    stream.emit(attached('a', { seq: 9 }));
    stream.emit({ ...queued, turn_id: 'old', seq: 10 });
    t.control.mockRejectedValueOnce(new Error('Control response lost'));
    if (kind === 'accepted send') h.recovery('a')!.beginSubmit()('new');
    else h.refreshSession('a', { resume: true });
    await vi.advanceTimersByTimeAsync(kind === 'accepted send' ? 15_400 : 400);
    expect(t.control.mock.lastCall?.[1].attach).toEqual([{ session_id: 'a', attach_id: 3, after: 10, epoch: 'epoch-1' }]);
    stream.emit(attached('a', { attach_id: 2, reset: false, seq: 11, missed: [first] }));
    stream.emit(second);
    expect(applied).toEqual([10]);
    expect(connected).toHaveBeenLastCalledWith(false);
    stream.emit(attached('a', { attach_id: 3, reset: false, seq: 12, missed: [first, second] }));
    stream.emit(second);
    expect(applied).toEqual([10, 11, 12]);
    expect([...queue]).toEqual(kind === 'queue cancellation' ? ['later'] : ['old', 'new', 'later']);
    expect(connected).toHaveBeenLastCalledWith(true);
    await vi.advanceTimersByTimeAsync(0);
    stream.lose();
    stream.open();
    await vi.advanceTimersByTimeAsync(0);
    expect(t.control.mock.lastCall?.[1].attach).toEqual([{ session_id: 'a', attach_id: 1, after: 12, epoch: 'epoch-1' }]);
  },
);

it.each([25_500, 35_500])('takes the first snapshot after %i ms of gateway service', async (serviceMs) => {
  vi.useFakeTimers();
  const t = attachTransport();
  let done = Date.now();
  t.control.mockImplementation(async (_id, body) => {
    done = Math.max(done, Date.now()) + serviceMs;
    await new Promise((resolve) => setTimeout(resolve, done - Date.now()));
    for (const { session_id, attach_id } of body.attach) t.streams[0].emit(attached(session_id, { attach_id, seq: 10 }));
    return { attached: body.attach, detached: body.detach, missing: [] };
  });
  const h = hub = new SessionSubscriptionHub(t.client);
  const connected = vi.fn();
  h.subscribeSession('a', vi.fn());
  h.subscribeConnection(connected, 'a');
  await vi.advanceTimersByTimeAsync(120_000);
  expect(connected).toHaveBeenLastCalledWith(true);
  expect(t.control.mock.calls.length).toBeLessThanOrEqual(3);
  expect(t.streams).toHaveLength(1);
});

it('waits longer for proof after an unknown outcome and resets the wait on proof', async () => {
  vi.useFakeTimers();
  const t = attachTransport();
  const h = hub = new SessionSubscriptionHub(t.client);
  t.control.mockRejectedValueOnce(new GatewayError(500, 'Watch installation failed'));
  h.subscribeSession('a', vi.fn());
  await vi.advanceTimersByTimeAsync(50_000);
  expect(t.control).toHaveBeenCalledTimes(2);
  t.streams[0].emit(attached('a', { attach_id: 2 }));
  h.refreshSession('a');
  await vi.advanceTimersByTimeAsync(30_399);
  expect(t.control).toHaveBeenCalledTimes(3);
  await vi.advanceTimersByTimeAsync(1);
  expect(t.control).toHaveBeenCalledTimes(4);
});

it('repairs a recent watch after switching away before the retry', async () => {
  vi.useFakeTimers();
  let fail = false;
  const t = orderedGateway((sid) => {
    if (sid === 'a' && fail) { fail = false; return 500; }
  });
  const h = hub = new SessionSubscriptionHub(t.client);
  const connected = vi.fn();
  const release = h.subscribeSession('a', vi.fn());
  h.subscribeConnection(connected, 'a');
  await vi.advanceTimersByTimeAsync(0);
  fail = true;
  h.refreshSession('a', { resume: true });
  await vi.advanceTimersByTimeAsync(0);
  release();
  h.setOpenSession('b');
  h.subscribeSession('b', vi.fn());
  t.emit('a', 1);
  await vi.advanceTimersByTimeAsync(120_000);
  expect(t.control.mock.calls.filter(([, body]) => body.attach.some((item) => item.session_id === 'a'))).toHaveLength(3);
  expect(connected).toHaveBeenLastCalledWith(true);
  const returned = vi.fn();
  h.setOpenSession('a');
  h.subscribeSession('a', returned);
  expect(returned).toHaveBeenLastCalledWith(expect.objectContaining({ type: 'session.attached', seq: 1 }));
  t.emit('a', 2);
  expect(returned).toHaveBeenLastCalledWith(live('a', 2));
  expect(t.streams).toHaveLength(1);
});

it('does not occupy a gateway socket when a tab starts hidden', async () => {
  vi.useFakeTimers();
  const visibility = vi.spyOn(document, 'visibilityState', 'get').mockReturnValue('hidden');
  try {
    const t = attachTransport();
    hub = new SessionSubscriptionHub(t.client);
    hub.subscribeOpenSession('a', vi.fn());
    expect(t.streams).toHaveLength(0);
    visibility.mockReturnValue('visible');
    document.dispatchEvent(new Event('visibilitychange'));
    await vi.advanceTimersByTimeAsync(500);
    expect(t.streams).toHaveLength(1);
  } finally {
    visibility.mockRestore();
    document.dispatchEvent(new Event('visibilitychange'));
  }
});

it('puts attach, live and missed step events in the transcript store before a listener hears them', async () => {
  const store = new SessionTranscript(vi.fn());
  const t = attachTransport({ sessionTranscript: () => store } as never);
  hub = new SessionSubscriptionHub(t.client);
  const seen: (string | undefined)[] = [];
  hub.subscribeOpenSession('a', () => seen.push(store.steps('t')[0]?.assistant_prose));
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
  const stream = t.streams[0];
  const step = { id: 't:1', position: 1, revision: 1, status: 'running' as const, blocks: [], assistant_prose: 'One' };
  const { blocks: _blocks, assistant_prose: _prose, ...head } = step;
  const turn = { turn_id: 't', start: { turn_id: 't', request: 'Go' }, steps: [head], open_step: step };
  const text = (revision: number, seq: number, offset: number, value: string) => sseEvent('step.text', { session_id: 'a',
    turn_id: 't', step_id: 't:1', base_revision: revision - 1, revision, field: 'assistant_prose', offset, text: value, seq });
  stream.emit(attached('a', { seq: 1, turn }));
  stream.emit(text(2, 2, 3, ' two'));
  expect(seen).toEqual(['One', 'One two']);
  stream.lose();
  stream.open();
  await vi.waitFor(() => expect(t.control).toHaveBeenCalledTimes(2));
  const attach_id = (t.control.mock.calls[1][1] as { attach: { attach_id: number }[] }).attach[0].attach_id;
  stream.emit(attached('a', { attach_id, seq: 3, reset: false, missed: [text(3, 3, 7, ' three')],
    turn: { ...turn, steps: [{ ...head, revision: 3 }], open_step: undefined } }));
  expect(store.steps('t')).toEqual([{ ...step, revision: 3, assistant_prose: 'One two three' }]);
  expect(seen.at(-1)).toBe('One two three');
});
