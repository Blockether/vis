// @vitest-environment jsdom
import { ReadableStream } from 'node:stream/web';
import { TextEncoder } from 'node:util';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { act, cleanup, fireEvent, screen } from '@testing-library/react';

import { GatewayClient } from '../lib/gateway';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import gatewaySchema from '../../../../packages/vis-contract/resources/vis-contract/schema/gateway.json';
import type { SseEvent, TranscriptTurn } from '../lib/types';
import { renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';

const auditMs = gatewaySchema.$defs.subscription_ready_payload.properties.audit_after_ms.const;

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

async function quietTurn() {
  const streams: ReadableStreamDefaultController<Uint8Array>[] = [];
  const fetches = vi.fn(async () => ({
    ok: true,
    status: 200,
    body: new ReadableStream<Uint8Array>({
      start(controller) {
        streams.push(controller);
      },
    }),
  }));
  vi.stubGlobal('fetch', fetches);
  hub = new SessionSubscriptionHub(new GatewayClient({ url: 'https://gateway.example.com' }));
  const resync = vi.spyOn(hub, 'resync');
  const turnStatus = vi.fn<() => Promise<{ status: string } | null>>(async () => ({
    status: 'running',
  }));
  renderSessionScreen({
    session: sessionFixture({
      live: true,
      current_turn_id: 'turn-1',
      running_started_at: Date.now(),
      running_request: 'A quiet tool call',
    }),
    client: { turnStatus, turnTrace: async () => [] },
    subscriptions: {
      subscribeSession: hub.subscribeSession.bind(hub),
      subscribeConnection: hub.subscribeConnection.bind(hub),
      resync: hub.resync.bind(hub),
    },
  });
  await act(() => vi.advanceTimersByTimeAsync(0));
  return {
    fetches,
    resync,
    turnStatus,
    heartbeat: () => streams.at(-1)!.enqueue(new TextEncoder().encode(': ping\n\n')),
  };
}

// The ready frame grants a five-minute lease; a gap or wake does not wait for it.
describe('session metadata audit lease', () => {
  const ready: SseEvent = { type: 'subscription.ready', is_live: false, cursor: 9, audit_after_ms: auditMs };

  function open(live: boolean, read = async () => sessionFixture({ live: false, current_turn_id: null }),
    turnStatus = vi.fn(async () => null), turnTrace = vi.fn(async (): Promise<[]> => [])) {
    const session = vi.fn(read);
    const events = subscriptionHub();
    const resync = vi.fn();
    renderSessionScreen({
      client: { session, noteSessionGoal: () => null, turnTrace, turnStatus },
      subscriptions: {
        ...events, resync,
        subscribeConnection: (listener: (connected: boolean) => void) => {
          listener(live);
          return () => {};
        },
      },
    });
    return { session, events, resync };
  }

  async function advance(ms: number) {
    await act(() => vi.advanceTimersByTimeAsync(ms));
  }

  it('uses the ready lease and reads 12 times in a healthy hour', async () => {
    const { session, events } = open(true);
    await advance(0);
    session.mockClear();
    act(() => events.emit(ready));
    await advance(auditMs - 1);
    expect(session).not.toHaveBeenCalled();
    // Another ready with the same lease cannot keep a missed update hidden forever.
    act(() => events.emit(ready));
    await advance(1);
    expect(session).toHaveBeenCalledOnce();
    await advance(3_600_000 - auditMs);
    expect(session).toHaveBeenCalledTimes(12);
  });

  it('falls back to 30 seconds after an idle audit fails and restores the lease on success', async () => {
    const idle = sessionFixture({ live: false, current_turn_id: null });
    const read = vi.fn(async () => idle).mockResolvedValueOnce(idle).mockRejectedValueOnce(new Error('Offline'));
    const { session, events } = open(true, read);
    await advance(0);
    act(() => events.emit(ready));
    await advance(auditMs);
    expect(session).toHaveBeenCalledTimes(2);
    await advance(29_999);
    expect(session).toHaveBeenCalledTimes(2);
    await advance(1);
    expect(session).toHaveBeenCalledTimes(3);
    await advance(auditMs - 1);
    expect(session).toHaveBeenCalledTimes(3);
    await advance(1);
    expect(session).toHaveBeenCalledTimes(4);
  });

  it('keeps the legacy cadence until a gateway grants a lease', async () => {
    const { session } = open(true);
    await advance(0);
    session.mockClear();
    await advance(60_000);
    expect(session).toHaveBeenCalledTimes(2);
  });

  it('backs off failed reads when offline without delaying the first probe', async () => {
    const sessionUnavailable = async () => { throw new Error('Offline'); };
    const { session } = open(false, sessionUnavailable);
    await advance(0);
    session.mockClear();
    await advance(5000);
    expect(session).toHaveBeenCalledOnce();
    await advance(9999);
    expect(session).toHaveBeenCalledOnce();
    await advance(1);
    expect(session).toHaveBeenCalledTimes(2);
    await advance(3_600_000 - 15_000);
    expect(session).toHaveBeenCalledTimes(121);
  });

  it('adopts a remote turn when ready disagrees during a fresh idle audit', async () => {
    const idle = sessionFixture({ live: false, current_turn_id: null });
    const running = { ...idle, live: true, current_turn_id: 'remote', running_request: 'Remote request' };
    let release!: () => void;
    const pending = new Promise<typeof idle>((resolve) => { release = () => resolve(idle); });
    const read = vi.fn(async (_sid?: string, _signal?: AbortSignal): Promise<typeof idle> => running)
      .mockResolvedValueOnce(idle)
      .mockImplementationOnce(() => pending);
    const { session, events } = open(true, read);
    await advance(0);
    act(() => events.emit(ready));
    await advance(auditMs);
    expect(session).toHaveBeenCalledTimes(2);
    act(() => events.emit({ ...ready, cursor: 10, is_live: true, current_turn_id: 'remote' }));
    await act(async () => { release(); });
    await advance(0);
    expect(session).toHaveBeenCalledTimes(3);
    expect(read.mock.calls[1][1]?.aborted).toBe(true);
    expect(screen.getByText('Remote request')).toBeVisible();
  });

  it('keeps a second disagreement pending while its repair read is fresh', async () => {
    const idle = sessionFixture({ live: false, current_turn_id: null });
    let release!: () => void;
    const pending = new Promise<typeof idle>((resolve) => { release = () => resolve(idle); });
    const read = vi.fn(async () => idle).mockResolvedValueOnce(idle).mockImplementationOnce(() => pending);
    const { session, events } = open(true, read);
    await advance(0);
    const disagree = { ...ready, is_live: true, current_turn_id: 'changed' };
    act(() => events.emit(disagree));
    act(() => events.emit({ ...disagree, cursor: 10 }));
    expect(session).toHaveBeenCalledTimes(2);
    await act(async () => { release(); });
    await advance(gatewaySchema['x-vis-session-metadata-audit'].repair_retry_ms);
    expect(session).toHaveBeenCalledTimes(3);
  });

  it('supersedes a pending metadata read on a newer ready disagreement', async () => {
    const old = sessionFixture({ live: false, current_turn_id: null });
    let release!: () => void;
    const pending = new Promise<typeof old>((resolve) => {
      release = () => resolve({ ...old, title: 'Stale session title' });
    });
    const read = vi.fn(async (_sid?: string, _signal?: AbortSignal) => old).mockImplementationOnce(async () => old)
      .mockImplementationOnce(() => pending);
    const { session, events } = open(true, read);
    await advance(0);
    act(() => events.emit({ ...ready, is_live: true, current_turn_id: 'changed' }));
    await advance(0);
    expect(session).toHaveBeenCalledTimes(2);
    await advance(gatewaySchema['x-vis-session-metadata-audit'].disconnected_ms + 1);
    act(() => events.emit({ ...ready, cursor: 10, is_live: true, current_turn_id: 'changed' }));
    await advance(0);
    expect(session).toHaveBeenCalledTimes(3);
    expect(read.mock.calls[1][1]?.aborted).toBe(true);
    await act(async () => { release(); });
    expect(screen.queryByText('Stale session title')).toBeNull();
  });

  it('does not resurrect a turn from an audit older than a newer idle ready frame', async () => {
    const idle = sessionFixture({ live: false, current_turn_id: null });
    const finished = { ...idle, live: true, current_turn_id: 'brief-turn', running_request: 'A now-finished remote turn' };
    let finish!: (value: typeof idle) => void;
    const held = new Promise<typeof idle>((resolve) => { finish = resolve; });
    const read = vi.fn(async () => idle).mockResolvedValueOnce(idle).mockImplementationOnce(() => held);
    const { session, events } = open(true, read);
    await advance(0);
    act(() => events.emit({ ...ready, is_live: true, current_turn_id: 'brief-turn' }));
    expect(session).toHaveBeenCalledTimes(2);
    act(() => events.emit({ ...ready, cursor: 10, current_turn_id: null }));
    await act(async () => { finish(finished); });
    await advance(5_001);
    expect(screen.queryByText('A now-finished remote turn')).not.toBeInTheDocument();
  });

  it('does not leave the Stop button on if ready reports idle while adoption waits for a trace', async () => {
    const idle = sessionFixture({ live: false, current_turn_id: null });
    const running = { ...idle, live: true, current_turn_id: 'brief-turn', running_request: 'A remote turn' };
    const read = vi.fn(async () => idle).mockResolvedValueOnce(idle).mockResolvedValueOnce(running);
    let finish!: (steps: []) => void;
    const trace = vi.fn(() => new Promise<[]>((resolve) => { finish = resolve; }));
    const { events } = open(true, read, undefined, trace);
    await advance(0);
    act(() => events.emit({ ...ready, is_live: true, current_turn_id: 'brief-turn' }));
    await advance(0);
    expect(trace).toHaveBeenCalledOnce();
    act(() => events.emit({ ...ready, cursor: 10, current_turn_id: null }));
    await act(async () => { finish([]); });
    expect(screen.queryByRole('button', { name: 'Stop response' })).not.toBeInTheDocument();
  });

  it('recovers a remote running turn when its trace is temporarily unavailable', async () => {
    const idle = sessionFixture({ live: false, current_turn_id: null });
    const running = { ...idle, live: true, current_turn_id: 'remote-without-trace', running_request: 'Remote request with delayed trace' };
    const read = vi.fn(async (): Promise<typeof idle> => running).mockResolvedValueOnce(idle);
    const trace = vi.fn(async (): Promise<[]> => []).mockRejectedValueOnce(new Error('Temporary trace read failure'));
    const { events } = open(true, read, undefined, trace);
    await advance(0);
    act(() => events.emit({ ...ready, is_live: true, current_turn_id: 'remote-without-trace' }));
    await advance(0);
    expect(trace).toHaveBeenCalledOnce();
    await advance(30_000);
    expect(trace).toHaveBeenCalledTimes(2);
    expect(screen.getByText('Remote request with delayed trace')).toBeVisible();
    expect(screen.getByRole('button', { name: 'Stop response' })).toBeVisible();
  });

  it('does not wait for the lease when adoption is stuck on a trace read', async () => {
    const idle = sessionFixture({ live: false, current_turn_id: null });
    const running = { ...idle, live: true, current_turn_id: 'stuck-trace', running_request: 'A remote turn' };
    const read = vi.fn(async (): Promise<typeof idle> => running).mockResolvedValueOnce(idle);
    const trace = vi.fn(async (_sid?: string, _tid?: string, _signal?: AbortSignal): Promise<[]> => [])
      .mockImplementationOnce(() => new Promise<[]>(() => {}));
    const { events } = open(true, read, undefined, trace);
    await advance(0);
    act(() => events.emit({ ...ready, is_live: true, current_turn_id: 'stuck-trace' }));
    await advance(0);
    expect(trace).toHaveBeenCalledOnce();
    await advance(30_000);
    expect(trace).toHaveBeenCalledTimes(2);
    expect(trace.mock.calls[0][2]?.aborted).toBe(true);
    expect(screen.getByRole('button', { name: 'Stop response' })).toBeVisible();
  });

  it('clears a painted running turn within 30 seconds when its status probe is unavailable', async () => {
    const idle = sessionFixture({ live: false, current_turn_id: null });
    const running = { ...idle, live: true, current_turn_id: 'brief-turn', running_request: 'A remote turn' };
    const read = vi.fn(async () => idle).mockResolvedValueOnce(idle).mockResolvedValueOnce(running);
    const turnStatus = vi.fn(async () => { throw new Error('Temporary status read failure'); });
    const { session, events } = open(true, read, turnStatus);
    await advance(0);
    act(() => events.emit({ ...ready, is_live: true, current_turn_id: 'brief-turn' }));
    await advance(0);
    expect(screen.getByRole('button', { name: 'Stop response' })).toBeVisible();
    // The turn finishes, but the terminal event is lost and the fast probe fails.
    await advance(30_000);
    expect(turnStatus).toHaveBeenCalled();
    expect(session).toHaveBeenCalledTimes(3);
    expect(screen.queryByRole('button', { name: 'Stop response' })).not.toBeInTheDocument();
  });

  it('repairs disagreement, a replay gap and wake before the lease ends', async () => {
    const { session, events, resync } = open(true);
    await advance(0);
    session.mockClear();
    act(() => events.emit({ ...ready, is_live: true, current_turn_id: 'changed' }));
    await advance(0);
    expect(session).toHaveBeenCalledOnce();
    act(() => events.emit({ type: 'event.elided', reason: 'replay_unavailable', cursor: 2 }));
    await advance(0);
    expect(session).toHaveBeenCalledTimes(2);
    act(() => window.dispatchEvent(new Event('online')));
    await advance(250);
    expect(session).toHaveBeenCalledTimes(3);
    expect(resync).toHaveBeenCalledWith('wake');
  });
});

describe('quiet running turns', () => {
  // Regression: the turn timer ignored SSE comments and restarted a healthy stream.
  it('keeps one stream while heartbeats arrive during a quiet tool call', async () => {
    const { fetches, resync, turnStatus, heartbeat } = await quietTurn();
    for (let tick = 0; tick < 6; tick += 1) {
      await act(async () => {
        await vi.advanceTimersByTimeAsync(15_000);
        heartbeat();
        await vi.advanceTimersByTimeAsync(0);
      });
    }
    expect(turnStatus).toHaveBeenCalled();
    expect(resync).not.toHaveBeenCalled();
    expect(fetches).toHaveBeenCalledTimes(1);
  });

  it('lets the transport retry when both events and heartbeats stop', async () => {
    const { fetches, resync } = await quietTurn();
    await act(() => vi.advanceTimersByTimeAsync(44_999));
    expect(fetches).toHaveBeenCalledTimes(1);
    await act(() => vi.advanceTimersByTimeAsync(401));
    expect(fetches).toHaveBeenCalledTimes(2);
    expect(resync).not.toHaveBeenCalled();
  });

  it('replays only after two missing-turn verdicts agree', async () => {
    const { fetches, resync, turnStatus } = await quietTurn();
    turnStatus
      .mockResolvedValueOnce(null)
      .mockResolvedValueOnce({ status: 'running' })
      .mockResolvedValue(null);
    await act(() => vi.advanceTimersByTimeAsync(15_000));
    expect(resync).not.toHaveBeenCalled();
    await act(() => vi.advanceTimersByTimeAsync(5_000));
    expect(resync).not.toHaveBeenCalled();
    await act(() => vi.advanceTimersByTimeAsync(5_000));
    expect(resync).toHaveBeenCalledExactlyOnceWith('turn_unknown');
    expect(fetches).toHaveBeenCalledTimes(2);
  });

  // Regression: a sent message showed "sent your message" for about 60 s when the
  // stream lost `turn.started`. Heartbeats kept the stream, so only the 45 s stall
  // watchdog could recover it.
  it('reconnects once when a sent turn gets no frame while heartbeats arrive', async () => {
    const streams: ReadableStreamDefaultController<Uint8Array>[] = [];
    const fetches = vi.fn(async () => ({
      ok: true,
      status: 200,
      body: new ReadableStream<Uint8Array>({
        start(controller) {
          streams.push(controller);
        },
      }),
    }));
    vi.stubGlobal('fetch', fetches);
    hub = new SessionSubscriptionHub(new GatewayClient({ url: 'https://gateway.example.com' }));
    const resync = vi.spyOn(hub, 'resync');
    const turnStatus = vi.fn(async () => ({ status: 'running' }));
    const submitTurn = vi.fn(async () => ({ turn_id: 'turn-2', status: 'running' }));
    renderSessionScreen({
      client: { submitTurn, turnStatus, turnTrace: async () => [] },
      subscriptions: {
        subscribeSession: hub.subscribeSession.bind(hub),
        subscribeConnection: hub.subscribeConnection.bind(hub),
        resync: hub.resync.bind(hub),
      },
    });
    await act(() => vi.advanceTimersByTimeAsync(1_000));
    fireEvent.change(screen.getByLabelText('Message Vis'), { target: { value: 'Hello' } });
    await act(async () => {
      fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
      await vi.advanceTimersByTimeAsync(0);
    });
    expect(submitTurn).toHaveBeenCalledTimes(1);
    for (let tick = 0; tick < 4; tick += 1) {
      await act(async () => {
        await vi.advanceTimersByTimeAsync(5_000);
        streams.at(-1)!.enqueue(new TextEncoder().encode(': ping\n\n'));
        await vi.advanceTimersByTimeAsync(0);
      });
    }
    expect(resync).toHaveBeenCalledExactlyOnceWith('turn_silent');
    expect(fetches).toHaveBeenCalledTimes(2);
  });

  it.each(['completed', 'failed', 'cancelled'])(
    'settles a lost %s event from the registry',
    async (status) => {
      const { fetches, resync, turnStatus } = await quietTurn();
      turnStatus.mockResolvedValue({ status });
      await act(() => vi.advanceTimersByTimeAsync(10_000));
      await act(() => vi.advanceTimersByTimeAsync(20_000));
      expect(turnStatus).toHaveBeenCalledExactlyOnceWith('s1', 'turn-1');
      expect(resync).not.toHaveBeenCalled();
      expect(fetches).toHaveBeenCalledTimes(1);
    },
  );
});

it('does not restore a turn whose status arrived after leaving the screen', async () => {
  const client = new GatewayClient({ url: 'https://late-status.example.com' });
  const tid = 'turn-1';
  const meta = sessionFixture({ live: true, current_turn_id: tid, running_request: 'Wait for the result' });
  let finish!: (response: Response) => void;
  const fetchStatus = vi.fn(() => new Promise<Response>((resolve) => { finish = resolve; }));
  vi.stubGlobal('fetch', fetchStatus);
  const mount = () => renderSessionScreen({
    session: meta,
    client: {
      base: client.base,
      cachedRunningTurn: client.cachedRunningTurn.bind(client),
      rememberRunningTurn: client.rememberRunningTurn.bind(client),
      turnStatus: client.turnStatus.bind(client),
      turnTrace: async () => [],
    },
  });
  const first = mount();
  await act(() => vi.advanceTimersByTimeAsync(15_000));
  expect(fetchStatus).toHaveBeenCalledTimes(1);
  expect(screen.getByText('Wait for the result')).toBeInTheDocument();
  first.unmount();

  await act(async () => {
    finish(Response.json({ status: 'completed' }));
    await vi.advanceTimersByTimeAsync(0);
  });
  for (let visit = 0; visit < 2; visit++) {
    const reopened = mount();
    expect(screen.queryByText('Wait for the result')).not.toBeInTheDocument();
    await act(() => vi.advanceTimersByTimeAsync(0));
    expect(screen.queryByText('Wait for the result')).not.toBeInTheDocument();
    reopened.unmount();
  }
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
    let cached: { turn: typeof turn; seq: number } | null = { turn, seq: 5 };
    return {
      cachedRunningTurn: () => cached,
      rememberRunningTurn: (_sid: string, next: typeof turn | null, seq: number) => {
        cached = next && { turn: next, seq };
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
    const first = renderSessionScreen({ client, subscriptions: connected });
    expect(screen.getAllByText(waiting).length).toBeGreaterThan(0);
    await act(() => vi.advanceTimersByTimeAsync(0));
    expect(screen.queryByText(waiting)).not.toBeInTheDocument();
    expect(screen.getByText(answer)).toBeInTheDocument();
    first.unmount();

    renderSessionScreen({ client, subscriptions: connected });
    expect(screen.queryByText(waiting)).not.toBeInTheDocument();
    expect(screen.getByText(answer)).toBeInTheDocument();
  });

  it('uses a completed row from a warm read when wake revalidation returns unchanged', async () => {
    const previous = { ...completed, turn_id: 'previous', request: 'Earlier turn', content: [] };
    let rows: TranscriptTurn[] = [previous];
    const client = {
      ...cachedTurn(),
      cachedTranscript: () => rows,
      transcriptIfMoved: async () => null,
      turnStatus: async () => null,
    };
    renderSessionScreen({ client, subscriptions: connected });
    await act(() => vi.advanceTimersByTimeAsync(0));
    expect(screen.getAllByText(waiting).length).toBeGreaterThan(0);

    rows = [previous, completed];
    await act(async () => {
      window.dispatchEvent(new Event('online'));
      await vi.advanceTimersByTimeAsync(251);
    });
    expect(screen.queryByText(waiting)).not.toBeInTheDocument();
    expect(screen.getByText(answer)).toBeInTheDocument();
  });

  it('checks the cached turn on wake before the transcript has its answer', async () => {
    let finished = false;
    const turnStatus = vi.fn(async () => ({ status: finished ? 'completed' : 'running' }));
    const liveSession = sessionFixture({ live: true, current_turn_id: tid });
    const client = {
      ...cachedTurn(),
      session: async () => liveSession,
      turnStatus,
      transcript: async () => (finished ? [completed] : []),
    };
    const first = renderSessionScreen({ session: liveSession, client, subscriptions: connected });
    await act(() => vi.advanceTimersByTimeAsync(0));
    expect(screen.getAllByText(waiting).length).toBeGreaterThan(0);

    // The meta row still names the turn, but the registry already knows it ended.
    finished = true;
    await act(async () => {
      window.dispatchEvent(new Event('online'));
      await vi.advanceTimersByTimeAsync(251);
    });
    expect(turnStatus).toHaveBeenCalledWith('s1', tid);
    expect(screen.queryByText(waiting)).not.toBeInTheDocument();
    expect(screen.getByText(answer)).toBeInTheDocument();
    first.unmount();

    renderSessionScreen({
      session: liveSession,
      client: { ...client, cachedTranscript: () => [completed] },
      subscriptions: connected,
    });
    await act(() => vi.advanceTimersByTimeAsync(0));
    expect(screen.queryByText(waiting)).not.toBeInTheDocument();
    expect(screen.getByText(answer)).toBeInTheDocument();
  });
});
