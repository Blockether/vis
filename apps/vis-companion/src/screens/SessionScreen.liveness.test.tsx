// @vitest-environment jsdom
import { ReadableStream } from 'node:stream/web';
import { TextEncoder } from 'node:util';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { act, cleanup, fireEvent, screen } from '@testing-library/react';
import gatewayAnswers from '../../../../contract/fixtures/gateway-answers.json';
import gatewaySchema from '../../../../contract/schema/gateway.json';

import { attached, attachTransport } from '../lib/attach-test-fixture';
import { GatewayClient, GatewayError, type AttachControl } from '../lib/gateway';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import type { TranscriptTurn } from '../lib/types';
import { renderSessionScreen, subscriptionHub } from './session-screen-harness';

let hub: SessionSubscriptionHub | undefined;

beforeEach(() => {
  vi.useFakeTimers();
  vi.setSystemTime(new Date('2026-10-03T08:00:00Z'));
});

afterEach(async () => {
  cleanup();
  hub?.dispose();
  hub = undefined;
  await act(() => vi.advanceTimersByTimeAsync(0));
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe('a cached turn with no terminal frame', () => {
  const tid = 'missed-terminal';
  const answer = 'The wait is over.';
  const waiting = /Vis is waiting up to 290s/;
  const connected = {
    subscribeConnection: (listener: (connected: boolean) => void) => {
      listener(true);
      return () => {};
    },
  };
  const completed: TranscriptTurn = {
    turn_id: tid,
    request: 'Wait for the result',
    status: 'completed',
    content: [{ id: 'answer', type: 'prose', markdown: answer }],
    iterations: [],
  };

  function cachedTurn() {
    const turn = {
      id: tid,
      request: completed.request,
      answer: '',
      iterations: [],
      startedAt: Date.now(),
      progress: { kind: 'tool-call', iteration: 1, phrase: 'waiting up to 290s' },
      status: 'running',
    };
    let cached: { turn: typeof turn } | null = { turn };
    return {
      cachedRunningTurn: () => cached,
      rememberRunningTurn: (_sid: string, next: typeof turn | null) => {
        cached = next && { turn: next };
      },
    };
  }

  it('shows the persisted answer on the first open and the next open', async () => {
    const previous = { ...completed, turn_id: 'previous', request: 'Earlier turn', content: [] };
    let rows: TranscriptTurn[] = [previous];
    const client = {
      ...cachedTurn(),
      cachedTranscript: () => rows,
      transcriptIfMoved: async () => {
        if (rows.length === 2) return null;
        rows = [previous, completed];
        return rows;
      },
      turnStatus: async () => ({ status: 'completed' }),
    };
    const stream = subscriptionHub();
    const first = renderSessionScreen({ client, subscriptions: { ...connected, subscribeOpenSession: stream.subscribeSession } });
    expect(screen.getAllByText(waiting).length).toBeGreaterThan(0);
    await act(async () => {
      stream.emit(attached('s1'));
      await vi.advanceTimersByTimeAsync(0);
    });
    expect(screen.queryByText(waiting)).not.toBeInTheDocument();
    expect(screen.getByText(answer)).toBeInTheDocument();
    first.unmount();

    renderSessionScreen({ client, subscriptions: connected });
    expect(screen.queryByText(waiting)).not.toBeInTheDocument();
    expect(screen.getByText(answer)).toBeInTheDocument();
  });

  it('uses a completed row from a warm read when the cold read finds no change', async () => {
    const previous = { ...completed, turn_id: 'previous', request: 'Earlier turn', content: [] };
    let rows: TranscriptTurn[] = [previous];
    const client = {
      ...cachedTurn(),
      cachedTranscript: () => rows,
      transcriptIfMoved: async () => null,
      turnStatus: async () => null,
    };
    const stream = subscriptionHub();
    renderSessionScreen({ client, subscriptions: { ...connected, subscribeOpenSession: stream.subscribeSession } });
    expect(screen.getAllByText(waiting).length).toBeGreaterThan(0);

    rows = [previous, completed];
    await act(async () => {
      stream.emit(attached('s1'));
      await vi.advanceTimersByTimeAsync(0);
    });
    expect(screen.queryByText(waiting)).not.toBeInTheDocument();
    expect(screen.getByText(answer)).toBeInTheDocument();
  });

  it('does not apply an outgoing session status read to the next session', async () => {
    let answerStatus: (row: TranscriptTurn) => void = () => {};
    const turnStatus = vi.fn(() => new Promise<TranscriptTurn>((resolve) => { answerStatus = resolve; }));
    const transcript = vi.fn(async () => []);
    const stream = subscriptionHub();
    const view = renderSessionScreen({ client: { ...cachedTurn(), turnStatus, transcript },
      subscriptions: { ...connected, subscribeOpenSession: stream.subscribeSession } });
    act(() => stream.emit(attached('s1', { reset: false })));
    expect(turnStatus).toHaveBeenCalledOnce();
    view.rerenderSession('next');
    await act(async () => answerStatus(completed));
    expect(transcript).not.toHaveBeenCalled();
    expect(screen.queryByText(answer)).toBeNull();
  });
});

function bindHub(hub: SessionSubscriptionHub) {
  return {
    subscribeConnection: hub.subscribeConnection.bind(hub),
    subscribeSession: hub.subscribeSession.bind(hub),
    subscribeOpenSession: hub.subscribeOpenSession.bind(hub),
    refreshSession: hub.refreshSession.bind(hub),
    recovery: hub.recovery.bind(hub),
  };
}

it.each([1, 2])('refreshes one session once for %i accepted sends with no frames', async (count) => {
  let body!: ReadableStreamDefaultController<Uint8Array>;
  const write = (value: string) => body.enqueue(new TextEncoder().encode(value));
  const frame = (value: object) => write(`data: ${JSON.stringify(value)}\n\n`);
  const open = vi.fn(() => ({ ok: true, status: 200, body: new ReadableStream<Uint8Array>({
    start(controller) { body = controller; },
  }) }));
  const control = vi.fn((data: AttachControl) => Response.json({ attached: data.attach, detached: [], missing: [] }));
  vi.stubGlobal('fetch', async (input: string, init?: RequestInit) => {
    const path = new URL(input).pathname;
    if (path === '/v1/attach' && (!init?.method || init.method === 'GET')) return open();
    if (path === '/v1/attach/original-stream' && init?.method === 'POST') return control(JSON.parse(String(init.body)));
    throw new Error(`Unexpected request: ${init?.method} ${path}`);
  });
  const transport = new GatewayClient({ url: 'https://silent-submit.example.com' });
  hub = new SessionSubscriptionHub(transport);
  const submitTurn = vi.fn()
    .mockResolvedValueOnce({ turn_id: 'started', status: 'running' })
    .mockResolvedValueOnce({ turn_id: 'next', status: 'queued' });
  const turnStatus = vi.fn();
  renderSessionScreen({ client: { submitTurn, turnStatus }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  await act(async () => {
    frame({ type: 'stream.ready', stream_id: 'original-stream', epoch: 'epoch-1', max_sessions: 32 });
    frame(attached('s1', { seq: 7 }));
    await vi.advanceTimersByTimeAsync(0);
  });
  expect(control).toHaveBeenCalledOnce();
  const send = async (text: string) => {
    fireEvent.change(screen.getByLabelText('Message Vis'), { target: { value: text } });
    await act(async () => {
      fireEvent.click(screen.getByRole('button', { name: /^(Send|Queue) message$/ }));
      await vi.advanceTimersByTimeAsync(0);
    });
  };
  await send('Hello');
  expect(screen.getAllByText('Vis sent your message').length).toBeGreaterThan(0);
  await act(async () => {
    await vi.advanceTimersByTimeAsync(5_000);
    write(': ping\n\n');
  });
  if (count === 2) await send('Next message');
  expect(submitTurn).toHaveBeenCalledTimes(count);
  await act(async () => {
    await vi.advanceTimersByTimeAsync(9_999);
    write(': ping\n\n');
  });
  expect(control).toHaveBeenCalledOnce();
  await act(() => vi.advanceTimersByTimeAsync(1));
  expect(control).toHaveBeenCalledTimes(2);
  expect(control).toHaveBeenLastCalledWith({
    attach: [{ session_id: 's1', attach_id: 2, after: 7, epoch: 'epoch-1' }], detach: [],
  });
  const started = { type: 'turn.started', session_id: 's1', turn_id: 'started', request: 'Hello', seq: 8 };
  const queued = { type: 'turn.queued', session_id: 's1', turn_id: 'next', request: 'Next message', seq: 9 };
  await act(async () => {
    frame(attached('s1', { attach_id: 2, seq: count === 2 ? 10 : 9, reset: false,
      missed: count === 2 ? [started, queued] : [started],
      turn: { turn_id: 'started', iteration: 1, is_truncated: false,
        frames: [started, { type: 'content.block.delta', turn_id: 'started', iteration: 1,
          block_id: 'answer', field: 'markdown', offset: 0, text: 'Work in progress.' }] },
    }));
    await vi.advanceTimersByTimeAsync(25_000);
  });
  expect(screen.getByText('Work in progress.')).toBeInTheDocument();
  expect(screen.queryByText('Vis sent your message')).not.toBeInTheDocument();
  if (count === 2) expect(screen.getByText('Next message')).toBeInTheDocument();
  expect(control).toHaveBeenCalledTimes(2);
  expect(open).toHaveBeenCalledOnce();
  expect(turnStatus).not.toHaveBeenCalled();
});

it.each(['completed', 'failed', 'cancelled'] as const)('settles a %s turn on return with no terminal frame', async (status) => {
  const tid = 'while-hidden';
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const row: TranscriptTurn = { turn_id: tid, status, request: 'Wait for the result', iterations: [],
    content: [{ id: 'answer', type: 'prose', markdown: `Result: ${status}` }] };
  let ended = false;
  const turnStatus = vi.fn(async () => ended ? row : null);
  const transcript = vi.fn(async () => ended ? [row] : []);
  renderSessionScreen({ client: { turnStatus, transcript }, subscriptions: bindHub(hub) });
  await act(async () => {
    await vi.advanceTimersByTimeAsync(0);
    t.streams[0].emit(attached('s1', { seq: 8,
      turn: { turn_id: tid, iteration: 1, is_truncated: false, frames: [
        { type: 'turn.started', session_id: 's1', turn_id: tid, request: row.request, seq: 8 },
      ] },
    }));
    await vi.advanceTimersByTimeAsync(0);
  });
  expect(screen.getByRole('button', { name: 'Stop response' })).toBeInTheDocument();
  expect(turnStatus).not.toHaveBeenCalled();
  act(() => window.dispatchEvent(new Event('pagehide')));
  expect(t.streams[0].stop).toHaveBeenCalledOnce();
  ended = true;
  await act(async () => {
    window.dispatchEvent(new Event('pageshow'));
    await vi.advanceTimersByTimeAsync(251);
  });
  expect(t.streams).toHaveLength(2);
  expect(t.control).toHaveBeenCalledTimes(2);
  expect(t.control.mock.calls[1][1].attach).toEqual([{ session_id: 's1', attach_id: 1, epoch: 'epoch-1', after: 8 }]);
  await act(async () => {
    t.streams[1].emit(attached('s1', { seq: 9, reset: false }));
    await vi.advanceTimersByTimeAsync(0);
  });
  expect(turnStatus).toHaveBeenCalledExactlyOnceWith('s1', tid, expect.any(AbortSignal));
  expect(screen.queryByRole('button', { name: 'Stop response' })).not.toBeInTheDocument();
  expect(screen.getByText(`Result: ${status}`)).toBeInTheDocument();
});

it.each([true, false])('does not refresh when a start frame arrives before the submit reply: %s', async (beforeReply) => {
  const t = attachTransport({}, { autoAttach: true });
  hub = new SessionSubscriptionHub(t.client);
  let accept!: (row: { turn_id: string; status: string }) => void;
  const submitTurn = vi.fn(() => new Promise((resolve) => { accept = resolve; }));
  renderSessionScreen({ client: { submitTurn }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  fireEvent.change(screen.getByLabelText('Message Vis'), { target: { value: 'Hello' } });
  fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
  const started = { type: 'turn.started', session_id: 's1', turn_id: 'started', request: 'Hello', seq: 1 };
  await act(async () => {
    if (beforeReply) t.streams[0].emit(started);
    accept({ turn_id: 'started', status: 'running' });
    await vi.advanceTimersByTimeAsync(0);
    if (!beforeReply) t.streams[0].emit(started);
    await vi.advanceTimersByTimeAsync(16_000);
  });
  expect(submitTurn).toHaveBeenCalledOnce();
  expect(t.control).toHaveBeenCalledOnce();
});


function delayedSubmit() {
  let finish!: (row: { turn_id: string; status: string }) => void;
  const submitTurn = vi.fn(() => new Promise((resolve) => { finish = resolve; }));
  return { submitTurn, accept: (id: string, status = 'running') => finish({ turn_id: id, status }) };
}

function sendMessage(text: string) {
  fireEvent.change(screen.getByLabelText('Message Vis'), { target: { value: text } });
  fireEvent.click(screen.getByRole('button', { name: /^(Send|Queue) message$/ }));
}

const startTurn = (id: string, seq: number) => ({
  type: 'turn.started', session_id: 's1', turn_id: id, request: `Request ${id}`, seq,
});
const turnSnapshot = (id: string, seq: number) => ({
  turn_id: id, iteration: 1, is_truncated: false, frames: [startTurn(id, seq)],
});
const answerDelta = (id: string, seq: number, text: string, offset = 0) => ({
  type: 'content.block.delta', session_id: 's1', turn_id: id, iteration: 1,
  block_id: 'answer', field: 'markdown', text, offset, seq,
});

it.each([true, false])('recovers a queued send with other turn progress before its reply: %s', async (beforeReply) => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const { submitTurn, accept } = delayedSubmit();
  renderSessionScreen({ client: { submitTurn }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  const stream = t.streams[0];
  act(() => stream.emit(attached('s1', { seq: 1, turn: turnSnapshot('a', 1) })));
  sendMessage('Wait for turn B');
  const progress = { type: 'turn.progress', session_id: 's1', turn_id: 'a', iteration: 1, progress: 'provider-call', seq: 2 };
  await act(async () => {
    if (beforeReply) stream.emit(progress);
    accept('b', 'queued');
    await vi.advanceTimersByTimeAsync(0);
    if (!beforeReply) stream.emit(progress);
    await vi.advanceTimersByTimeAsync(15_000);
  });
  expect(t.control).toHaveBeenCalledTimes(2);
  expect(t.control.mock.calls[1][1].attach).toEqual([{ session_id: 's1', attach_id: 2, after: 2, epoch: 'epoch-1' }]);
  act(() => stream.emit(attached('s1', { attach_id: 2, seq: 3, reset: false, turn: turnSnapshot('a', 1), missed: [
    { type: 'turn.queued', session_id: 's1', turn_id: 'b', request: 'Wait for turn B', seq: 3 },
  ] })));
  expect(screen.getByText('Wait for turn B')).toBeInTheDocument();
});

it.each([true, false])('recovers a send after an unrelated snapshot with reset=%s', async (reset) => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const { submitTurn, accept } = delayedSubmit();
  renderSessionScreen({ client: { submitTurn }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  const stream = t.streams[0];
  if (!reset) {
    await act(async () => {
      stream.emit(attached('s1'));
      hub?.refreshSession('s1', { resume: true });
      await vi.advanceTimersByTimeAsync(0);
    });
  }
  const attachId = reset ? 1 : 2;
  sendMessage('Wait for turn B');
  await act(async () => {
    accept('b');
    await vi.advanceTimersByTimeAsync(5_000);
    stream.emit(attached('s1', { attach_id: attachId, reset, seq: 1 }));
    await vi.advanceTimersByTimeAsync(10_000);
  });
  expect(t.control).toHaveBeenCalledTimes(attachId + 1);
  expect(t.control.mock.calls[attachId][1].attach).toEqual([{ session_id: 's1', attach_id: attachId + 1, after: 1, epoch: 'epoch-1' }]);
});

it('reads an elided queue row and keeps a newer queue removal', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const { submitTurn, accept } = delayedSubmit();
  const first = { turnId: 'b', request: 'Long queued message', preview: 'Long queued message', attachments: [] };
  const removed = { turnId: 'c', request: 'Removed queued message', preview: 'Removed queued message', attachments: [] };
  let finishRead!: (row: { turns: (typeof first)[]; paused: null }) => void;
  const queuedTurns = vi.fn(() => new Promise((resolve) => { finishRead = resolve; }));
  renderSessionScreen({ client: { submitTurn, queuedTurns }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  const stream = t.streams[0];
  act(() => stream.emit(attached('s1', { seq: 1, turn: turnSnapshot('a', 1) })));
  sendMessage(first.request);
  await act(async () => {
    accept('b', 'queued');
    stream.emit({ type: 'event.elided', session_id: 's1', turn_id: 'b', event_type: 'turn.queued', reason: 'frame_size', seq: 2 });
    await vi.advanceTimersByTimeAsync(1);
  });
  expect(queuedTurns).toHaveBeenCalledOnce();
  await act(async () => {
    stream.emit({ type: 'turn.queued.deleted', session_id: 's1', turn_id: 'c', seq: 3 });
    finishRead({ turns: [first, removed], paused: null });
    await vi.advanceTimersByTimeAsync(16_000);
  });
  expect(screen.getByText(first.request)).toBeInTheDocument();
  expect(screen.queryByText(removed.request)).not.toBeInTheDocument();
  expect(t.control).toHaveBeenCalledOnce();
});

it('reads the attach snapshot after an elided start', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const { submitTurn, accept } = delayedSubmit();
  renderSessionScreen({ client: { submitTurn }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  const stream = t.streams[0];
  act(() => stream.emit(attached('s1', { seq: 1 })));
  sendMessage('Long running message');
  await act(async () => {
    accept('b');
    stream.emit({ type: 'event.elided', session_id: 's1', turn_id: 'b', event_type: 'turn.started', reason: 'frame_size', seq: 2 });
    await vi.advanceTimersByTimeAsync(0);
  });
  expect(t.control.mock.calls[1][1].attach).toEqual([{ session_id: 's1', attach_id: 2 }]);
  await act(async () => {
    stream.emit(attached('s1', { attach_id: 2, seq: 3, reset: false, turn: { ...turnSnapshot('b', 2),
      frames: [startTurn('b', 2), answerDelta('b', 3, 'Running after a cut.')],
    } }));
    await vi.advanceTimersByTimeAsync(16_000);
  });
  expect(screen.getByText('Running after a cut.')).toBeInTheDocument();
  expect(t.control).toHaveBeenCalledTimes(2);
});

it('keeps the painted turn when a late reply says it started instead of queued', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const { submitTurn, accept } = delayedSubmit();
  renderSessionScreen({ client: { submitTurn }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  const stream = t.streams[0];
  act(() => stream.emit(attached('s1', { seq: 1, turn: turnSnapshot('a', 1) })));
  sendMessage('Start turn B');
  await act(async () => {
    stream.emit(startTurn('b', 2));
    stream.emit(answerDelta('b', 3, 'Answer from turn B.'));
    await vi.advanceTimersByTimeAsync(200);
  });
  expect(screen.getByText('Answer from turn B.')).toBeInTheDocument();
  await act(async () => accept('b'));
  expect(screen.getByText('Answer from turn B.')).toBeInTheDocument();
});

it('keeps newer turn text after a late reply to an ended turn', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const { submitTurn, accept } = delayedSubmit();
  renderSessionScreen({ client: { submitTurn }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  const stream = t.streams[0];
  act(() => stream.emit(attached('s1')));
  sendMessage('Start turn A');
  await act(async () => {
    stream.emit(startTurn('a', 1));
    stream.emit({ type: 'turn.completed', session_id: 's1', turn_id: 'a', seq: 2 });
    stream.emit(startTurn('c', 3));
    stream.emit(answerDelta('c', 4, 'New text'));
    await vi.advanceTimersByTimeAsync(200);
  });
  await act(async () => accept('a'));
  await act(async () => {
    stream.emit(answerDelta('c', 5, ' continues.', 'New text'.length));
    await vi.advanceTimersByTimeAsync(200);
  });
  expect(screen.getByText('New text continues.')).toBeInTheDocument();
});


it('does not bring an ended send back after the reply', async () => {
  const t = attachTransport({}, { autoAttach: true });
  hub = new SessionSubscriptionHub(t.client);
  const { submitTurn, accept } = delayedSubmit();
  renderSessionScreen({ client: { submitTurn }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  sendMessage('Start turn A');
  await act(async () => {
    t.streams[0].emit({ type: 'turn.completed', session_id: 's1', turn_id: 'a', seq: 1 });
    await vi.advanceTimersByTimeAsync(200);
  });
  await act(async () => {
    accept('a');
    await vi.advanceTimersByTimeAsync(16_000);
  });
  expect(screen.queryByRole('button', { name: 'Stop response' })).not.toBeInTheDocument();
  expect(screen.queryByText('Vis sent your message')).not.toBeInTheDocument();
  expect(t.control).toHaveBeenCalledOnce();
});

it('uses one queue read and one trailing read for a burst of elisions', async () => {
  const t = attachTransport({}, { autoAttach: true });
  hub = new SessionSubscriptionHub(t.client);
  const reads: { signal: AbortSignal; finish: (row: { turns: object[]; paused: null }) => void }[] = [];
  const queuedTurns = vi.fn((_sid: string, signal: AbortSignal) => new Promise<{ turns: object[]; paused: null }>((finish) => {
    reads.push({ signal, finish });
  }));
  const row = (turnId: string, request: string) => ({ turnId, request, preview: request, attachments: [] });
  const first = row('first', 'First queued message');
  const last = row('last', 'Latest queued message');
  renderSessionScreen({ client: { queuedTurns }, subscriptions: bindHub(hub) });
  await act(() => vi.advanceTimersByTimeAsync(0));
  await act(async () => {
    for (let seq = 1; seq <= 8; seq++) {
      t.streams[0].emit({ type: 'event.elided', session_id: 's1', turn_id: `queued-${seq}`,
        event_type: 'turn.queued', reason: 'frame_size', seq });
    }
  });
  expect(queuedTurns).toHaveBeenCalledOnce();
  expect(reads[0].signal.aborted).toBe(false);
  await act(async () => reads[0].finish({ turns: [first], paused: null }));
  expect(queuedTurns).toHaveBeenCalledTimes(2);
  expect(reads[0].signal.aborted).toBe(false);
  expect(screen.getByText(first.preview)).toBeInTheDocument();
  await act(async () => reads[1].finish({ turns: [first, last], paused: null }));
  expect(queuedTurns).toHaveBeenCalledTimes(2);
  expect(screen.getByText(last.preview)).toBeInTheDocument();
});

it.each(['matching', 'matching late', 'idle', 'idle with stored row', 'unproven', 'missing'])(
  'shares start recovery with the send deadline when the snapshot is %s', async (snapshot) => {
    const t = attachTransport();
    hub = new SessionSubscriptionHub(t.client);
    const { submitTurn, accept } = delayedSubmit();
    const request = 'Long running message';
    const row: TranscriptTurn = { turn_id: 'b', status: 'completed', request, iterations: [],
      content: [{ id: 'answer', type: 'prose', markdown: 'Stored answer.' }] };
    let stored = snapshot === 'idle with stored row';
    const turnStatus = vi.fn(async () => stored ? row : null);
    const transcript = vi.fn(async () => stored ? [row] : []);
    renderSessionScreen({ client: { submitTurn, turnStatus, transcript }, subscriptions: bindHub(hub) });
    await act(() => vi.advanceTimersByTimeAsync(0));
    const stream = t.streams[0];
    act(() => stream.emit(attached('s1', { seq: 1 })));
    sendMessage(request);
    await act(async () => {
      accept('b');
      await vi.advanceTimersByTimeAsync(14_000);
      stream.emit({ type: 'event.elided', session_id: 's1', turn_id: 'b', event_type: 'turn.started', reason: 'frame_size', seq: 2 });
      await vi.advanceTimersByTimeAsync(1_100);
    });
    expect(t.control).toHaveBeenCalledTimes(2);
    const turn = { ...turnSnapshot('b', 2), frames: [startTurn('b', 2), answerDelta('b', 3, 'Visible answer.')] };
    if (snapshot === 'matching late') await act(() => vi.advanceTimersByTimeAsync(4_000));
    const matching = snapshot.startsWith('matching');
    if (snapshot === 'idle') stored = true;
    if (snapshot !== 'missing') {
      await act(async () => stream.emit(attached('s1', { attach_id: 2, seq: 3, reset: false,
        turn: matching ? turn : null,
      })));
    }
    await act(() => vi.advanceTimersByTimeAsync(10_000));
    const retry = snapshot === 'missing' || snapshot === 'unproven';
    if (retry) {
      expect(t.control.mock.calls[2]?.[1].attach).toEqual([{ session_id: 's1', attach_id: 3 }]);
      act(() => stream.emit(attached('s1', { attach_id: 3, seq: 3, turn })));
    }
    await act(() => vi.advanceTimersByTimeAsync(25_000));
    expect(t.control).toHaveBeenCalledTimes(retry ? 3 : 2);
    expect(t.streams).toHaveLength(1);
    expect(stream.stop).not.toHaveBeenCalled();
    if (matching) expect(screen.getByText('Visible answer.')).toBeInTheDocument();
    if (stored) {
      expect(turnStatus).toHaveBeenCalledTimes(snapshot === 'idle' ? 1 : 0);
      expect(screen.getByText('Stored answer.')).toBeInTheDocument();
    }
  });

const tick = (ms = 0) => act(() => vi.advanceTimersByTimeAsync(ms));
const stub = (id: string, seq: number, event_type = 'turn.started') => ({
  type: 'event.elided', session_id: 's1', turn_id: id, event_type, reason: 'frame_size', seq,
});
const stored = (id: string, request: string): TranscriptTurn => ({
  turn_id: id, status: 'completed', request, iterations: [],
  content: [{ id: 'answer', type: 'prose', markdown: `Stored answer ${id}.` }],
});
const setup = (client = {}) => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  renderSessionScreen({ client, subscriptions: bindHub(hub) });
  return { ...t, get stream() { return t.streams[0]; } };
};

it('does not resume past a queued frame whose canonical read failed', async () => {
  const queuedTurns = vi.fn(async () => { throw new Error('Temporary GET failure'); });
  let rows: object[] = [];
  const t = setup({ queuedTurns, cachedQueuedTurns: () => rows });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => t.stream.emit(stub('b', 11, 'turn.queued')));
  await tick();
  expect(queuedTurns).toHaveBeenCalledTimes(1);
  act(() => { t.stream.lose(); t.stream.open(); });
  await tick();
  const replacement = t.control.mock.calls.at(-1)?.[1].attach[0];
  expect(replacement).toEqual({ session_id: 's1', attach_id: 1 });
  rows = [{ turnId: 'b', request: 'Recovered queue row', preview: 'Recovered queue row', attachments: [] }];
  act(() => t.stream.emit(attached('s1', { attach_id: 1, seq: 11, turn: turnSnapshot('a', 10) })));
  await tick(32_000);
  expect(screen.getByText('Recovered queue row')).toBeInTheDocument();
  expect(queuedTurns).toHaveBeenCalledTimes(1);
  act(() => { t.stream.lose(); t.stream.open(); });
  await tick();
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 11, epoch: 'epoch-1' }]);
});

it('does not resume past an elided start when neither snapshot nor row proves it', async () => {
  const t = setup({ turnStatus: async () => null });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  act(() => t.stream.emit(stub('b', 11)));
  await tick();
  act(() => t.stream.emit(attached('s1', { attach_id: 2, seq: 12 })));
  await tick(8_000);
  expect(t.control.mock.calls[2]?.[1].attach).toEqual([{ session_id: 's1', attach_id: 3 }]);
});

it('cancels the 8 second fallback when independent cold history proves the turn', async () => {
  const row = stored('b', 'Large completed prompt');
  let history: TranscriptTurn[] = [];
  const turnStatus = vi.fn(() => new Promise(() => {}));
  const t = setup({ turnStatus, openingTranscript: async () => history, transcriptIfMoved: async () => history });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  act(() => t.stream.emit(stub('b', 11)));
  await tick();
  history = [row];
  act(() => t.stream.emit(attached('s1', { attach_id: 2, seq: 12, reset: true })));
  await tick();
  expect(screen.getByText('Stored answer b.')).toBeInTheDocument();
  await tick(8_000);
  expect(t.control).toHaveBeenCalledTimes(2);
  act(() => { t.stream.lose(); t.stream.open(); });
  await tick();
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 12, epoch: 'epoch-1' }]);
});

it('does not render a duplicate prompt before the direct receipt when history wins', async () => {
  const { submitTurn, accept } = delayedSubmit();
  const prompt = 'Large direct prompt while the reply is pending';
  const row = stored('b', prompt);
  let rows: TranscriptTurn[] = [];
  const t = setup({ submitTurn, cachedTranscript: () => rows, openingTranscript: async () => rows,
    transcriptIfMoved: async () => rows, turnStatus: async () => null });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  sendMessage(prompt);
  act(() => t.stream.emit(stub('b', 11)));
  await tick();
  rows = [row];
  act(() => t.stream.emit(attached('s1', { attach_id: 2, seq: 12, reset: true })));
  await tick();
  expect(screen.getAllByText('Stored answer b.')).toHaveLength(1);
  expect(screen.getAllByText(prompt)).toHaveLength(1);
  await act(async () => accept('b'));
  expect(screen.getAllByText(prompt)).toHaveLength(1);
  expect(screen.queryByRole('button', { name: 'Stop response' })).not.toBeInTheDocument();
});

it('does not post a deferred receipt recovery after the already pending snapshot proves the receipt', async () => {
  const { submitTurn, accept } = delayedSubmit();
  const t = setup({ submitTurn });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await act(async () => hub!.refreshSession('s1', { resume: true }));
  await tick();
  expect(t.control).toHaveBeenCalledTimes(2);
  sendMessage('Wait for a snapshot already on its way');
  await act(async () => accept('b'));
  await tick(15_100);
  expect(t.control).toHaveBeenCalledTimes(2);
  act(() => t.stream.emit(attached('s1', { attach_id: 2, seq: 12, reset: false, turn: turnSnapshot('b', 11) })));
  await tick();
  expect(screen.getByText('Request b')).toBeInTheDocument();
  expect(t.control).toHaveBeenCalledTimes(2);
});

it('does not use a sibling row with the same prompt as proof of the local send', async () => {
  const { submitTurn, accept } = delayedSubmit();
  const prompt = 'Send the same prompt';
  let history: TranscriptTurn[] = [];
  const t = setup({ submitTurn, openingTranscript: async () => history, turnStatus: async () => null });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  sendMessage(prompt);
  act(() => t.stream.emit(stub('sibling', 11)));
  await tick();
  history = [stored('sibling', prompt)];
  act(() => t.stream.emit(attached('s1', { attach_id: 2, seq: 12 })));
  await tick();
  await act(async () => accept('local'));
  expect(screen.getAllByText(prompt)).toHaveLength(2);
  expect(screen.getByRole('button', { name: 'Stop response' })).toBeInTheDocument();
  await tick(15_000);
  expect(t.control.mock.calls[2]?.[1].attach).toEqual([{ session_id: 's1', attach_id: 3, after: 12, epoch: 'epoch-1' }]);
});

it.each([true, false])('offers a cursor only after every cold read succeeds: %s', async (ok) => {
  const queuedTurns = vi.fn(async () => { throw new Error('Queue read failed'); });
  let finishViews: (found: boolean) => void = () => {};
  const liveViews = vi.fn()
    .mockResolvedValueOnce([])
    .mockImplementationOnce(() => new Promise((resolve, reject) => {
      finishViews = (found) => found ? resolve([]) : reject(new Error('View read failed'));
    }));
  const t = setup({ queuedTurns, liveViews });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  act(() => t.stream.emit(stub('b', 11, 'turn.queued')));
  await tick();
  act(() => { t.stream.lose(); t.stream.open(); });
  await tick();
  expect(t.control.mock.calls[1][1].attach).toEqual([{ session_id: 's1', attach_id: 1 }]);
  act(() => t.stream.emit(attached('s1', { seq: 11 })));
  await tick();
  expect(liveViews).toHaveBeenCalledTimes(2);
  expect(hub?.recovery('s1')?.hasElisions).toBe(true);
  await act(async () => finishViews(ok));
  act(() => { t.stream.lose(); t.stream.open(); });
  await tick();
  const resume = ok ? { after: 11, epoch: 'epoch-1' } : {};
  expect(t.control.mock.calls[2][1].attach).toEqual([{ session_id: 's1', attach_id: 1, ...resume }]);
});

it('waits for the cold queue read before reading queue elisions', async () => {
  const row = { turnId: 'b', request: 'Latest queued message', preview: 'Latest queued message', attachments: [] };
  const queuedTurns = vi.fn(async () => ({ turns: [row], paused: null }));
  let finishMeta: () => void = () => {};
  const session = vi.fn(() => new Promise((resolve) => {
    finishMeta = () => resolve({ id: 's1' });
  }));
  const t = setup({ session, queuedTurns });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  act(() => {
    t.stream.emit(stub('b', 11, 'turn.queued'));
    t.stream.emit(stub('b', 12, 'turn.queued.updated'));
  });
  await tick();
  expect(queuedTurns).not.toHaveBeenCalled();
  await act(async () => finishMeta());
  expect(queuedTurns).toHaveBeenCalledOnce();
  expect(screen.getByText(row.preview)).toBeInTheDocument();
});


const reconnect = <T extends ReturnType<typeof setup>>(t: T) => {
  act(() => { t.stream.lose(); t.stream.open(); });
  return tick();
};

it.each(['turn.queued.deleted', 'turn.queued.drained', 'turn.queued.moved'])('applies the canonical queue before resuming after %s', async (type) => {
  const row = (id: string) => ({ turnId: id, request: `Queue ${id}`, preview: `Queue ${id}`, attachments: [] });
  const live = (id: string, seq: number) => ({ type: 'turn.queued', session_id: 's1', turn_id: id, seq, request: `Queue ${id}` });
  let finishQueue!: () => void;
  const queuedTurns = vi.fn(() => new Promise((resolve) => {
    finishQueue = () => resolve({ turns: [row('c'), row('a')], paused: null });
  }));
  const t = setup({ queuedTurns });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('running', 10) })));
  await tick();
  act(() => {
    t.stream.emit(live('b', 11));
    t.stream.emit({ type: 'turn.queued.moved', session_id: 's1', seq: 12, queue: ['a', 'b', 'c'] });
    t.stream.emit({ type: 'session.detail', session_id: 's1', attach_id: 1 });
  });
  expect(screen.getByText('Queue b')).toBeInTheDocument();
  // The earlier deltas and the read can be in the same millisecond.
  act(() => {
    t.stream.emit(stub('b', 13, type));
    t.stream.emit(live('d', 14));
  });
  await act(async () => finishQueue());
  expect(queuedTurns).toHaveBeenCalledOnce();
  expect(screen.queryByText('Queue b')).not.toBeInTheDocument();
  expect(screen.getAllByText(/^Queue [acd]$/).map((item) => item.textContent)).toEqual(['Queue c', 'Queue a', 'Queue d']);
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 14, epoch: 'epoch-1' }]);
});

it('resumes after a settled trace proves a stream stub without an iteration', async () => {
  const full = { ...stored('a', 'Request a'), iterations: [{ position: 0 }], iterations_total: 1 };
  let rows: TranscriptTurn[] = [];
  const liveViews = vi.fn().mockResolvedValueOnce([]).mockRejectedValueOnce(new Error('View read failed')).mockResolvedValue([]);
  const t = setup({ liveViews, openingTranscript: async () => rows, transcript: async () => rows,
    turnStatus: async () => ({ status: 'completed', content: full.content }) });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => t.stream.emit(stub('a', 11, 'block.output')));
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1 }]);
  rows = [full];
  act(() => t.stream.emit(attached('s1', { seq: 12 })));
  await tick(400);
  expect(screen.getByText('Stored answer a.')).toBeInTheDocument();
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 12, epoch: 'epoch-1' }]);
});

it('resumes after the next snapshot carries the complete frame for a stream stub', async () => {
  const liveViews = vi.fn().mockResolvedValueOnce([]).mockRejectedValueOnce(new Error('View read failed')).mockResolvedValue([]);
  const t = setup({ liveViews });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => t.stream.emit(stub('a', 11, 'block.output')));
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1 }]);
  const frame = { type: 'block.output', session_id: 's1', turn_id: 'a', iteration: 1,
    form_index: 0, code: 'print(1)', stdout: '1', seq: 11 };
  const turn = turnSnapshot('a', 10);
  act(() => t.stream.emit(attached('s1', { seq: 12, turn: { ...turn, frames: [...turn.frames, frame] } })));
  await tick(400);
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 12, epoch: 'epoch-1' }]);
});

it('does not resume on a partial step or a failed trace read', async () => {
  const turnTrace = vi.fn().mockRejectedValue(new Error('Trace read failed'));
  const t = setup({ turnTrace });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => t.stream.emit(stub('a', 11, 'block.output')));
  await reconnect(t);
  const turn = { ...turnSnapshot('a', 10), iteration: 2 };
  act(() => t.stream.emit(attached('s1', { seq: 12, turn })));
  await tick();
  expect(turnTrace).toHaveBeenCalledOnce();
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1 }]);
});

it.each([false, true])('checks proof at the HTTP slot and keeps unrelated attaches: %s', async (other) => {
  const client = new GatewayClient({ url: 'https://control-slot.example.com' });
  const t = attachTransport({ updateAttach: client.updateAttach.bind(client) });
  const posts: AttachControl[] = [];
  const slots: (() => void)[] = [];
  vi.stubGlobal('fetch', async (url: string, init?: RequestInit) => {
    if (new URL(url).pathname.startsWith('/v1/attach/hold-')) {
      await new Promise<void>((resolve) => slots.push(resolve));
      return Response.json({ attached: [], detached: [], missing: [] });
    }
    const body = JSON.parse(String(init?.body)) as AttachControl;
    posts.push(body);
    return Response.json({ attached: body.attach, detached: body.detach, missing: [] });
  });
  hub = new SessionSubscriptionHub(t.client);
  const releaseOld = other ? hub.subscribeSession('old', () => {}) : undefined;
  let finishHistory!: () => void;
  const row = stored('a', 'The large request');
  renderSessionScreen({ client: { openingTranscript: () => new Promise((resolve) => {
    finishHistory = () => resolve([row]);
  }) }, subscriptions: bindHub(hub) });
  await tick();
  const stream = t.streams[0];
  releaseOld?.();
  for (const { session_id, attach_id } of posts[0].attach) {
    act(() => stream.emit(attached(session_id, { attach_id, seq: 10 })));
  }
  if (other) await tick(299_999);
  await tick();
  const holds = Array.from({ length: 4 }, (_, index) => client.updateAttach(`hold-${index}`, { attach: [], detach: [] }));
  expect(slots).toHaveLength(4);
  let off: (() => void) | undefined;
  try {
    act(() => {
      stream.emit(stub('a', 11));
      if (other) off = hub!.subscribeSession('s2', () => {});
    });
    await tick(other ? 1 : 0);
    expect(posts).toHaveLength(1);
    await act(async () => finishHistory());
    expect(screen.getByText('Stored answer a.')).toBeInTheDocument();
  } finally {
    await act(async () => { slots.forEach((release) => release()); await Promise.all(holds); });
  }
  await tick();
  expect(posts.slice(1)).toEqual(other ? [{ attach: [{ session_id: 's2', attach_id: 3 }], detach: ['old'] }] : []);
  act(() => stream.emit({ type: 'turn.queued', session_id: 's1', seq: 12, turn_id: 'b', request: 'Still attached' }));
  await tick(200);
  expect(screen.getByText('Still attached')).toBeInTheDocument();
  off?.();
});


it('keeps a clipped settled trace unresolved until the full trace is read', async () => {
  const tail = { ...stored('a', 'Request a'), iterations: [{ position: 2 }], iterations_offset: 1, iterations_total: 2 };
  let rows: TranscriptTurn[] = [];
  const turnTrace = vi.fn().mockRejectedValueOnce(new Error('Trace read failed'))
    .mockResolvedValue([{ position: 1 }, { position: 2 }]);
  const t = setup({ turnTrace, openingTranscript: async () => rows, transcript: async () => rows,
    turnStatus: async () => null });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => t.stream.emit(stub('a', 11, 'block.output')));
  await reconnect(t);
  rows = [tail];
  act(() => t.stream.emit(attached('s1', { seq: 12 })));
  await tick();
  expect(screen.getByText('Stored answer a.')).toBeInTheDocument();
  expect(turnTrace).toHaveBeenCalledOnce();
  expect(hub?.recovery('s1')?.traceElisions('a')).toHaveLength(1);
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 12, epoch: 'epoch-1' }]);
  act(() => t.stream.emit(attached('s1', { seq: 12, reset: false })));
  await tick();
  expect(turnTrace).toHaveBeenCalledTimes(2);
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 12, epoch: 'epoch-1' }]);
});

it('repairs a block stub with the settled transcript row and resumes from the terminal frame', async () => {
  // gateway.json $defs.transcript leaves row status open. The gateway answer fixture supplies it.
  const { status } = gatewayAnswers.answers['GET /v1/sessions/:sid/transcript'].turns[0];
  // The by-ID route uses $defs.turn, including $defs.turn_execution_terminal_status.
  const byId = gatewayAnswers.answers['GET /v1/sessions/:sid/turns/:tid'];
  expect(gatewaySchema.$defs.turn_execution_terminal_status.enum).toContain(byId.status);
  expect(status).not.toBe(byId.status);
  const row: TranscriptTurn = { ...stored('a', 'Run a tool'), status,
    iterations_offset: 3, iterations_total: 3, iteration_count: 3 };
  const turnStatus = vi.fn(async () => byId);
  const turnTrace = vi.fn(async () => [{ position: 1 }, { position: 2 }, { position: 3 }]);
  const t = setup({ transcript: async () => [row], turnStatus, turnTrace });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => {
    t.stream.emit({ ...stub('a', 12, 'block.output'), iteration: 2 });
    t.stream.emit({ type: 'turn.completed', session_id: 's1', turn_id: 'a', seq: 14 });
  });
  await tick(200);
  expect(screen.getByText('Stored answer a.')).toBeInTheDocument();
  expect(turnStatus).not.toHaveBeenCalled();
  await reconnect(t);
  expect({ reads: turnTrace.mock.calls.length, unresolved: hub?.recovery('s1')?.traceElisions('a').length,
    after: t.control.mock.calls.at(-1)?.[1].attach?.[0]?.after }).toEqual({ reads: 1, unresolved: 0, after: 14 });
});

const byIdStatuses = gatewaySchema.$defs.turn_settled_status.oneOf.flatMap((status) =>
  status.enum ?? gatewaySchema.$defs.turn_execution_terminal_status.enum);

it.each([...byIdStatuses, gatewaySchema.$defs.turn_open_status.enum[2]])(
  'checks the by-ID turn status %s when the transcript still shows a running turn', async (status) => {
    const running = { ...stored('a', 'Run a tool'), status: 'running' };
    let rows: TranscriptTurn[] = [];
    const turnStatus = vi.fn(async () => ({ status, iteration_count: 1 }));
    const turnTrace = vi.fn(async () => [{ position: 1 }]);
    const t = setup({ openingTranscript: async () => rows, turnStatus, turnTrace });
    await tick();
    act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
    await tick();
    act(() => t.stream.emit({ ...stub('a', 11, 'block.output'), iteration: 1 }));
    await reconnect(t);
    rows = [running];
    act(() => t.stream.emit(attached('s1', { seq: 12 })));
    await tick();
    expect(turnStatus).toHaveBeenCalledOnce();
    const settled = byIdStatuses.includes(status);
    expect(turnTrace).toHaveBeenCalledTimes(settled ? 1 : 0);
    expect(hub?.recovery('s1')?.traceElisions('a')).toHaveLength(settled ? 0 : 1);
  },
);

it('clears an elided terminal from its stored turn', async () => {
  const row = stored('a', 'Request a');
  const turnStatus = vi.fn(async () => row);
  let history: TranscriptTurn[] = [];
  const t = setup({ turnStatus, transcript: async () => history });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  history = [row];
  act(() => t.stream.emit(stub('a', 11, 'turn.completed')));
  await tick();
  expect(turnStatus).toHaveBeenCalledOnce();
  expect(screen.getByText('Stored answer a.')).toBeInTheDocument();
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 11, epoch: 'epoch-1' }]);
});

it('keeps proof gaps across stream loss and drops them when the recent session is evicted', async () => {
  const t = attachTransport();
  hub = new SessionSubscriptionHub(t.client);
  const client = { queuedTurns: vi.fn(async () => { throw new Error('Queue read failed'); }) };
  const sub = bindHub(hub);
  const view = renderSessionScreen({ client, subscriptions: sub });
  const off = hub.subscribeFleet(() => {});
  await tick();
  const stream = t.streams[0];
  act(() => stream.emit(attached('s1', { seq: 10 })));
  await tick();
  act(() => stream.emit(stub('b', 11, 'turn.queued')));
  await tick();
  const recovery = hub.recovery('s1');
  expect(recovery?.hasElisions).toBe(true);
  view.unmount();
  act(() => { stream.lose(); stream.open(); });
  await tick();
  expect(hub.recovery('s1')).toBe(recovery);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1 }]);
  act(() => stream.emit(attached('s1', { seq: 11 })));
  await tick(5 * 60_000);
  expect(hub.recovery('s1')).toBeUndefined();
  expect(t.control.mock.calls.at(-1)?.[1]).toEqual({ attach: [], detach: ['s1'] });
  renderSessionScreen({ client, subscriptions: sub });
  await tick();
  expect(hub.recovery('s1')?.hasElisions).toBe(false);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 2 }]);
  off();
});


it('keeps the stream gap when a truncated snapshot omits its frame', async () => {
  const t = setup({ turnStatus: async () => ({ status: 'running', request: 'Request a' }) });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => t.stream.emit(stub('a', 11, 'block.output')));
  await reconnect(t);
  const turn = { ...turnSnapshot('a', 10), is_truncated: true };
  act(() => t.stream.emit(attached('s1', { seq: 12, turn })));
  await tick();
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1 }]);
});


it('keeps an unbound local send when a queue read drops bound rows', async () => {
  const { submitTurn, accept } = delayedSubmit();
  const queuedTurns = vi.fn(async () => ({ turns: [], paused: null }));
  const t = setup({ submitTurn, queuedTurns });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  sendMessage('Local pending message');
  expect(screen.getByText('Local pending message')).toBeInTheDocument();
  act(() => {
    t.stream.emit({ type: 'turn.queued', session_id: 's1', seq: 11, turn_id: 'b', request: 'Old bound row' });
    t.stream.emit({ type: 'session.detail', session_id: 's1', attach_id: 1 });
  });
  expect(screen.getByText('Old bound row')).toBeInTheDocument();
  act(() => t.stream.emit(stub('b', 12, 'turn.queued.deleted')));
  await tick();
  expect(queuedTurns).toHaveBeenCalledOnce();
  expect(screen.queryByText('Old bound row')).not.toBeInTheDocument();
  expect(screen.getByText('Local pending message')).toBeInTheDocument();
  await act(async () => accept('local'));
  expect(screen.getAllByText('Local pending message')).toHaveLength(1);
});

// A cancelled row's text goes back to the message box; these look at the rows.
const NOT_COMPOSER = { ignore: 'script, style, [role="textbox"]' };

it.each([false, true])('does not resurrect a removed row when the queued send reply is late: elided=%s', async (elided) => {
  const { submitTurn, accept } = delayedSubmit();
  const queued = { turnId: 'b', request: 'Message B', preview: 'Message B', attachments: [] };
  const queuedTurns = vi.fn().mockResolvedValueOnce({ turns: [queued], paused: null })
    .mockResolvedValueOnce({ turns: [], paused: null });
  const t = setup({ submitTurn, queuedTurns });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  sendMessage('Message B');
  act(() => t.stream.emit(stub('b', 11, 'turn.queued')));
  await tick();
  expect(screen.getByText('Message B')).toBeInTheDocument();
  act(() => t.stream.emit(elided ? stub('b', 12, 'turn.queued.deleted') : {
    type: 'turn.queued.deleted', seq: 12, session_id: 's1', turn_id: 'b', request: 'Message B', reason: 'cancelled',
  }));
  await tick(200);
  expect(screen.queryByText('Message B', NOT_COMPOSER)).not.toBeInTheDocument();
  await act(async () => accept('b', 'queued'));
  expect(screen.queryByText('Message B', NOT_COMPOSER)).not.toBeInTheDocument();
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 12, epoch: 'epoch-1' }]);
});

// An in-place edit must not leave a queue position on the next, unrelated send.
async function editFirstRow() {
  await act(async () => fireEvent.click(screen.getByRole('button', { name: 'Edit queued message 1' })));
  const field = screen.getByLabelText('Queued message text');
  fireEvent.change(field, { target: { value: 'Changed in place' } });
  await act(async () => fireEvent.keyDown(field, { key: 'Enter', metaKey: true }));
  expect(field).not.toBeInTheDocument();
  expect(screen.getByText('Changed in place')).toBeInTheDocument();
}

const editQueuedTurn = async (_sid: string, turnId: string, _token: string, action: string) => {
  const request = action === 'save' ? 'Changed in place' : 'Edit me';
  return { turnId, request, preview: request, attachments: [] };
};

it.each([false, true])('does not move a removed row when the queued reply is late: elided=%s', async (elided) => {
  const { submitTurn, accept } = delayedSubmit();
  const row = { turnId: 'edit', request: 'Edit me', preview: 'Edit me', attachments: [] };
  const queuedTurns = vi.fn().mockResolvedValue({ turns: [], paused: null });
  const moveQueuedTurn = vi.fn(async () => {});
  const t = setup({ submitTurn, cachedQueuedTurns: () => [row], queuedTurns, moveQueuedTurn,
    editQueuedTurn });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  await editFirstRow();
  sendMessage('Edited message');
  act(() => {
    t.stream.emit({ type: 'turn.queued', seq: 11, session_id: 's1', turn_id: 'b', request: 'Edited message' });
    t.stream.emit({ type: 'session.detail', session_id: 's1', attach_id: 1 });
  });
  expect(screen.getByText('Edited message')).toBeInTheDocument();
  act(() => t.stream.emit(elided ? stub('b', 12, 'turn.queued.deleted') : {
    type: 'turn.queued.deleted', seq: 12, session_id: 's1', turn_id: 'b', request: 'Edited message', reason: 'cancelled',
  }));
  await tick(200);
  expect(screen.queryByText('Edited message', NOT_COMPOSER)).not.toBeInTheDocument();
  await act(async () => accept('b', 'queued'));
  expect(moveQueuedTurn).not.toHaveBeenCalled();
});

it.each(['complete', 'partial', 'failed'])('replaces only the held clipped trace: %s', async (proof) => {
  const tail = [{ ...stored('a', 'Request a'), iterations_offset: 1, iterations_total: 2,
    iterations: [{ position: 2 }] }, stored('later', 'Later request')];
  let history: TranscriptTurn[] = [];
  const turnStatus = vi.fn(async () => null);
  const turnTrace = vi.fn(async (_sid: string, tid: string) => {
    if (tid !== 'a' || proof === 'failed') throw new Error('Trace read failed');
    const first = { position: 1, assistant_prose: 'Recovered old step' };
    return proof === 'complete' ? [first, { position: 2 }] : [first];
  });
  const transcript = vi.fn(async () => history);
  const t = setup({ transcript, openingTranscript: transcript, turnStatus, turnTrace });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => t.stream.emit(stub('a', 11, 'block.output')));
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1 }]);
  history = tail;
  act(() => t.stream.emit(attached('s1', { seq: 90, turn: turnSnapshot('open', 90) })));
  await tick();
  expect(turnTrace.mock.calls.map(([, tid]) => tid)).toEqual(['a']);
  if (proof === 'complete') expect(screen.getByText('Recovered old step')).toBeInTheDocument();
  else expect(screen.queryByText('Recovered old step')).not.toBeInTheDocument();
  expect(turnStatus).not.toHaveBeenCalled();
  expect(hub?.recovery('s1')?.traceElisions('a')).toHaveLength(proof === 'complete' ? 0 : 1);
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 90, epoch: 'epoch-1' }]);
});


it.each(['partial', 'complete', 'retry'])('uses an earlier transcript page to recover the old stream: %s', async (proof) => {
  const complete = proof === 'complete';
  let nearOldest: (() => void) | undefined;
  vi.stubGlobal('IntersectionObserver', class {
    private readonly notify: IntersectionObserverCallback;
    constructor(notify: IntersectionObserverCallback) { this.notify = notify; }
    observe(target: Element) {
      if (!target.hasAttribute('data-earlier-turns')) return;
      nearOldest = () => this.notify([{ target, isIntersecting: true } as IntersectionObserverEntry], this as never);
    }
    unobserve() {}
    disconnect() {}
    takeRecords() { return []; }
  });
  const steps = [{ position: 1 }, { position: 2 }];
  const old = { ...stored('a', 'Request a'), position: 9, iterations_total: 2, iterations: complete ? steps : steps.slice(1),
    iterations_offset: complete ? 0 : 1 };
  let history: TranscriptTurn[] = [];
  let offset = 1;
  let finishTrace!: (steps: typeof old.iterations) => void;
  const turnTrace = vi.fn(() => new Promise<typeof old.iterations>((resolve) => { finishTrace = resolve; }));
  const transcriptEarlier = vi.fn(async () => {
    offset = 0;
    return [old, ...history.filter((row) => row.turn_id !== old.turn_id)];
  });
  const t = setup({ openingTranscript: async () => history,
    transcriptEarlier, turnTrace, transcriptWindow: () => ({ offset, total: offset + history.length }) });
  let finishCold: ((ok: boolean) => void) | undefined;
  const stop = hub!.subscribeSession('s1', (event) => {
    if (event.type === 'session.attached' && event.seq === 90) finishCold = hub?.recovery('s1')?.coldRead();
  });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => t.stream.emit(stub('a', 11, 'block.output')));
  await reconnect(t);
  history = [{ ...old, iterations_offset: 1, iterations: steps.slice(1) }, { ...stored('later', 'Later request'), position: 3 }];
  act(() => t.stream.emit(attached('s1', { seq: 90, turn: turnSnapshot('open', 90) })));
  await tick(500);
  expect(turnTrace).toHaveBeenCalledOnce();
  act(() => nearOldest?.());
  await tick();
  expect(transcriptEarlier).toHaveBeenCalledOnce();
  expect(turnTrace).toHaveBeenCalledOnce();
  expect(screen.getAllByText('Request a')).toHaveLength(1);
  expect(screen.getByText('Request a').compareDocumentPosition(screen.getByText('Later request')) &
    Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
  // A full page is proof. A partial page joins the read and permits one retry.
  await act(async () => finishTrace(proof === 'partial' ? steps : []));
  expect(turnTrace).toHaveBeenCalledTimes(proof === 'retry' ? 2 : 1);
  if (proof === 'retry') await act(async () => finishTrace(steps));
  await act(async () => finishCold?.(true));
  stop();
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 90, epoch: 'epoch-1' }]);
});


it.each([false, true])('does not use a queued reply after deletion that never bound the send: elided=%s', async (elided) => {
  const { submitTurn, accept } = delayedSubmit();
  const row = { turnId: 'edit', request: 'Edit me', preview: 'Edit me', attachments: [] };
  const queuedTurns = vi.fn(async () => ({ turns: [], paused: null }));
  const moveQueuedTurn = vi.fn(async () => {});
  const t = setup({ submitTurn, cachedQueuedTurns: () => [row], queuedTurns, moveQueuedTurn,
    editQueuedTurn });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  await editFirstRow();
  sendMessage('Send the edit');
  act(() => t.stream.emit(stub('b', 11, 'turn.queued')));
  await tick(200);
  expect(queuedTurns).toHaveBeenCalledOnce();
  act(() => t.stream.emit(elided ? stub('b', 12, 'turn.queued.deleted') : {
    type: 'turn.queued.deleted', seq: 12, session_id: 's1', turn_id: 'b', reason: 'cancelled',
  }));
  await tick(200);
  expect(queuedTurns).toHaveBeenCalledTimes(elided ? 2 : 1);
  await act(async () => accept('b', 'queued'));
  expect(moveQueuedTurn).not.toHaveBeenCalled();
  expect(screen.queryByText('Send the edit')).not.toBeInTheDocument();
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 12, epoch: 'epoch-1' }]);
});

it('bounds reads of parked clipped traces across explicit attaches', async () => {
  const rows = Array.from({ length: 10 }, (_, i) => ({ ...stored(`old-${i}`, `Old request ${i}`),
    iterations: [{ position: 2 }], iterations_offset: 1, iterations_total: 2 }));
  let history: TranscriptTurn[] = [];
  const turnTrace = vi.fn(async () => { throw new GatewayError(404, 'Missing trace'); });
  const t = setup({ openingTranscript: async () => history, turnTrace });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  act(() => rows.forEach(({ turn_id }, i) => t.stream.emit(stub(turn_id, 11 + i, 'block.output'))));
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1 }]);
  history = rows;
  act(() => t.stream.emit(attached('s1', { seq: 30 })));
  await tick();
  expect(turnTrace.mock.calls.length).toBeGreaterThan(0);
  expect(turnTrace.mock.calls.length).toBeLessThan(rows.length);
  expect(hub?.recovery('s1')?.traceElisions()).toHaveLength(rows.length);
  const firstBatch = turnTrace.mock.calls.length;
  await tick(45_000);
  expect(turnTrace).toHaveBeenCalledTimes(firstBatch);
  act(() => t.stream.emit(stub('new-start', 31)));
  await tick();
  const [startRepair] = t.control.mock.calls.at(-1)![1].attach!;
  expect(startRepair).toEqual({ session_id: 's1', attach_id: 2 });
  act(() => t.stream.emit(attached('s1', { seq: 31, attach_id: startRepair.attach_id,
    turn: turnSnapshot('new-start', 31) })));
  await tick();
  expect(turnTrace).toHaveBeenCalledTimes(firstBatch);
  for (let i = 0; i < 10; i += 1) {
    await reconnect(t);
    expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 31, epoch: 'epoch-1' }]);
    act(() => t.stream.emit(attached('s1', { seq: 31, reset: false, turn: turnSnapshot('new-start', 31) })));
    await tick();
  }
  expect(turnTrace).toHaveBeenCalledTimes(rows.length * 3);
  expect(hub?.recovery('s1')?.traceElisions()).toHaveLength(rows.length);
});

it.each([true, false])('does not read an old gap by ID outside a cold page: other reads succeed=%s', async (ok) => {
  let history: TranscriptTurn[] = [];
  const turnStatus = vi.fn(async () => null);
  const turnTrace = vi.fn();
  const liveViews = vi.fn().mockResolvedValueOnce([]).mockImplementationOnce(async () => {
    if (!ok) throw new Error('View read failed');
    return [];
  });
  const t = setup({ openingTranscript: async () => history, turnStatus, turnTrace, liveViews });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('missing', 10) })));
  await tick();
  act(() => {
    t.stream.emit(stub('missing', 11, 'block.output'));
    t.stream.emit(stub('also-missing', 12, 'turn.completed'));
  });
  await tick();
  turnStatus.mockClear();
  await reconnect(t);
  history = [stored('later', 'Later request')];
  act(() => t.stream.emit(attached('s1', { seq: 30 })));
  await tick();
  expect(turnStatus).not.toHaveBeenCalled();
  expect(turnTrace).not.toHaveBeenCalled();
  expect(hub?.recovery('s1')?.elisions(() => true)).toHaveLength(ok ? 0 : 2);
  expect(!!screen.queryByText('Request missing')).toBe(!ok);
  await reconnect(t);
  const resume = ok ? { after: 30, epoch: 'epoch-1' } : {};
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, ...resume }]);
});


it('parks a missing terminal row and applies it in place on an explicit attach', async () => {
  const row = stored('ended', 'Request ended');
  let history: TranscriptTurn[] = [];
  let ready = false;
  const turnStatus = vi.fn(async () => ready ? row : null);
  const t = setup({ openingTranscript: async () => history, turnStatus });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  act(() => t.stream.emit(stub('ended', 11, 'turn.completed')));
  await tick();
  turnStatus.mockClear();
  await reconnect(t);
  history = [{ ...row, status: 'running', content: [] }, stored('later', 'Later request')];
  act(() => t.stream.emit(attached('s1', { seq: 20 })));
  await tick();
  expect(turnStatus).toHaveBeenCalledOnce();
  expect(hub?.recovery('s1')?.elisions((item) => item.type === 'turn.completed')).toHaveLength(1);
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach).toEqual([{ session_id: 's1', attach_id: 1, after: 20, epoch: 'epoch-1' }]);
  ready = true;
  act(() => t.stream.emit(attached('s1', { seq: 20, reset: false })));
  await tick();
  const answer = screen.getByText('Stored answer ended.');
  expect(answer.compareDocumentPosition(screen.getByText('Later request')) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
  expect(hub?.recovery('s1')?.elisions((item) => item.type === 'turn.completed')).toHaveLength(0);
});


it('shows reconnecting until the replacement snapshot applies', async () => {
  const t = setup();
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  expect(screen.queryByText('Reconnecting')).not.toBeInTheDocument();
  hub!.refreshSession('s1');
  await tick(5000);
  expect(screen.queryByText('Reconnecting')).toBeInTheDocument();
  act(() => t.stream.emit(attached('s1', { attach_id: 2, seq: 11 })));
  await tick();
  expect(screen.queryByText('Reconnecting')).not.toBeInTheDocument();
});


it('keeps processing the old generation after a refused automatic attach control', async () => {
  const { submitTurn, accept } = delayedSubmit();
  const t = setup({ submitTurn });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  // The gateway rejects the whole body before replacing the old registration.
  t.control.mockRejectedValueOnce(new GatewayError(409, 'Control refused'));
  sendMessage('Accepted B while A runs');
  await act(async () => accept('b', 'queued'));
  await tick(15_200);
  expect(t.control).toHaveBeenCalledTimes(2);
  act(() => {
    t.stream.emit({ type: 'turn.queued', session_id: 's1', turn_id: 'b', request: 'Accepted B while A runs', seq: 11 });
    t.stream.emit({ type: 'session.detail', session_id: 's1', attach_id: 1 });
  });
  await tick(40_000);
  expect(t.streams).toHaveLength(1);
  const onOld = !!screen.queryByText('Accepted B while A runs');
  const controlsBeforeReconnect = t.control.mock.calls.length;
  await reconnect(t);
  act(() => t.stream.emit(attached('s1', { seq: 11, reset: false, turn: turnSnapshot('a', 10), missed: [
    { type: 'turn.queued', session_id: 's1', turn_id: 'b', request: 'Accepted B while A runs', seq: 11 },
  ] })));
  await tick(200);
  expect([onOld, controlsBeforeReconnect, !!screen.queryByText('Accepted B while A runs')]).toEqual([true, 2, true]);
});


it('does not resume an initial cold open whose queue metadata read failed with no elision', async () => {
  const realQueue = [{ turnId: 'old', request: 'Queued before open', preview: 'Queued before open', attachments: [] }];
  let cache: typeof realQueue = [];
  const session = vi.fn().mockRejectedValueOnce(new Error('Cold meta GET failed'))
    .mockImplementation(async () => { cache = realQueue; return { id: 's1', live: true }; });
  const t = setup({ session, cachedQueuedTurns: () => cache });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  expect(session).toHaveBeenCalledOnce();
  expect(screen.queryByText('Queued before open')).toBeNull();
  await reconnect(t);
  const after = t.control.mock.calls.at(-1)?.[1].attach?.[0]?.after;
  act(() => t.stream.emit(attached('s1', { seq: 10, reset: after === undefined, turn: turnSnapshot('a', 10) })));
  await tick();
  expect([after, session.mock.calls.length, !!screen.queryByText('Queued before open')]).toEqual([undefined, 2, true]);
});

it.each(['turn.queued.updated', 'turn.queued.deleted'])('retires old queue elisions after a full %s', async (type) => {
  const queuedTurns = vi.fn(async () => { throw new Error('Queue GET failed'); });
  const t = setup({ queuedTurns });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  act(() => {
    t.stream.emit(stub('b', 11, 'turn.queued'));
    t.stream.emit(stub('b', 12, 'turn.queued.updated'));
  });
  await tick();
  act(() => t.stream.emit({ type, session_id: 's1', seq: 13, turn_id: 'b', request: 'Edited queue request' }));
  await tick(200);
  expect(!!screen.queryByText('Edited queue request')).toBe(type === 'turn.queued.updated');
  await reconnect(t);
  expect(t.control.mock.calls.at(-1)?.[1].attach?.[0]?.after).toBe(13);
});

const qrow = (id: string, request = 'Queued ' + id) => ({ turnId: id, request, preview: request, attachments: [] });
const queueFrame = (id: string, seq: number, request = 'Queued ' + id) => ({ type: 'turn.queued', session_id: 's1', seq, turn_id: id, request });
const attachAfter = (t: ReturnType<typeof setup>) => t.control.mock.calls.at(-1)?.[1].attach?.[0]?.after;

it('no late move after reset removes a bound send without any observed deletion or elision', async () => {
  const { submitTurn, accept } = delayedSubmit();
  let queue = [qrow('edit', 'Edit me')];
  const moveQueuedTurn = vi.fn(async () => { throw new GatewayError(404, 'Gone'); });
  const t = setup({ submitTurn, cachedQueuedTurns: () => queue, moveQueuedTurn, editQueuedTurn });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10, turn: turnSnapshot('a', 10) })));
  await tick();
  await editFirstRow();
  sendMessage('Edited prompt');
  act(() => t.stream.emit(queueFrame('b', 11, 'Edited prompt')));
  await tick(200);
  expect(screen.getByText('Edited prompt')).toBeInTheDocument();
  await reconnect(t);
  expect(attachAfter(t)).toBe(11);
  queue = [];
  act(() => t.stream.emit(attached('s1', { seq: 90, turn: turnSnapshot('a', 10) })));
  await tick();
  expect(screen.queryByText('Edited prompt')).toBeNull();
  await act(async () => accept('b', 'queued'));
  expect(screen.queryByText('Edited prompt')).toBeNull();
  expect([moveQueuedTurn.mock.calls.length, !!screen.queryByText(/Could not restore the queue position/)]).toEqual([0, false]);
});


it.each(['transcript', 'views', 'inputs'] as const)('does not resume after a failed cold %s read', async (domain) => {
  const read = () => vi.fn().mockResolvedValue([]);
  const reads = { transcript: read(), views: read(), inputs: read() };
  reads[domain].mockRejectedValueOnce(new Error('Read failed'));
  const t = setup({ openingTranscript: reads.transcript, liveViews: reads.views, inputViews: reads.inputs });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  expect(reads[domain]).toHaveBeenCalledOnce();
  await reconnect(t);
  expect(attachAfter(t)).toBeUndefined();
});


it('keeps other queue elisions after a full removal', async () => {
  const queuedTurns = vi.fn(async () => { throw new Error('Queue GET failed'); });
  const t = setup({ queuedTurns });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  act(() => {
    t.stream.emit(stub('b', 11, 'turn.queued'));
    t.stream.emit(stub('c', 12, 'turn.queued.updated'));
    t.stream.emit(stub('b', 13, 'turn.queued.moved'));
    t.stream.emit({ type: 'turn.queued.deleted', session_id: 's1', turn_id: 'b', seq: 14 });
  });
  await tick(200);
  expect(hub?.recovery('s1')?.queueElisions().map((item) => item.seq)).toEqual([12, 13]);
  await reconnect(t);
  expect(attachAfter(t)).toBeUndefined();
});

it('limits cold retries to four attempts for the shared snapshot', async () => {
  const session = vi.fn(async () => ({ id: 's1' }));
  for (let i = 0; i < 4; i++) session.mockRejectedValueOnce(new Error('Read failed'));
  const transcript = vi.fn(async () => []);
  const t = setup({ session, openingTranscript: transcript });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick(45_000);
  expect(session).toHaveBeenCalledTimes(4);
  expect(transcript).not.toHaveBeenCalled();
  expect(t.control).toHaveBeenCalledOnce();
  await reconnect(t);
  expect(attachAfter(t)).toBeUndefined();
  act(() => t.stream.emit(attached('s1', { seq: 15 })));
  await tick();
  expect(session).toHaveBeenCalledTimes(5);
  expect(transcript).toHaveBeenCalledOnce();
  await reconnect(t);
  expect(attachAfter(t)).toBe(15);
});

it('ignores a cold read result from an older generation', async () => {
  let finishOld!: (views: []) => void;
  let finishCurrent!: (views: []) => void;
  const liveViews = vi.fn()
    .mockImplementationOnce(() => new Promise<[]>(resolve => { finishOld = resolve; }))
    .mockImplementationOnce(() => new Promise<[]>(resolve => { finishCurrent = resolve; }));
  const t = setup({ liveViews });
  await tick();
  act(() => t.stream.emit(attached('s1', { seq: 10 })));
  await tick();
  await reconnect(t);
  expect(attachAfter(t)).toBeUndefined();
  act(() => t.stream.emit(attached('s1', { seq: 15 })));
  await tick();
  await act(async () => finishOld([]));
  expect(hub?.recovery('s1')?.baselineIncomplete).toBe(true);
  await act(async () => finishCurrent([]));
  await reconnect(t);
  expect(attachAfter(t)).toBe(15);
});
