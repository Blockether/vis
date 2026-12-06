// @vitest-environment jsdom
import { ReadableStream } from 'node:stream/web';
import { TextEncoder } from 'node:util';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { act, cleanup, fireEvent, screen } from '@testing-library/react';

import { attached, attachTransport } from '../lib/attach-test-fixture';
import { GatewayClient, type AttachControl } from '../lib/gateway';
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
    subscribeOpenSession: hub.subscribeOpenSession.bind(hub),
    refreshSession: hub.refreshSession.bind(hub),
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
