// @vitest-environment jsdom
import { ReadableStream } from 'node:stream/web';
import { TextEncoder } from 'node:util';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

const finish = vi.hoisted(() => vi.fn());
const start = vi.hoisted(() => vi.fn(() => ({ request_id: 'req-stream', finish })));
vi.mock('./diagnostics', () => ({ startGatewayRequestDiagnostic: start }));

import { GatewayClient, onGatewayIncompatible, onGatewayUnauthorized } from './gateway';

let stop: (() => void) | undefined;

beforeEach(() => {
  vi.useFakeTimers();
  vi.setSystemTime(new Date('2026-10-03T08:00:00Z'));
  start.mockClear();
  finish.mockClear();
});

afterEach(async () => {
  stop?.();
  stop = undefined;
  await vi.advanceTimersByTimeAsync(0);
  vi.useRealTimers();
  vi.unstubAllGlobals();
});

function subscribe() {
  const client = new GatewayClient({ url: 'https://gateway.example.com', token: 'private-token' });
  const onEvent = vi.fn();
  const options = { reason: 'wake' as const };
  stop = client.streamAttach(onEvent, options);
  return onEvent;
}

function responseStream() {
  let controller!: ReadableStreamDefaultController<Uint8Array>;
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => ({
      ok: true,
      status: 200,
      body: new ReadableStream<Uint8Array>({
        start(value) {
          controller = value;
          value.enqueue(new TextEncoder().encode('data: {"type":"stream.ready","stream_id":"private-stream","epoch":"e","max_sessions":32}\n\n'));
        },
      }),
    })),
  );
  return {
    write: (text: string) => controller.enqueue(new TextEncoder().encode(text)),
    close: () => controller.close(),
  };
}

describe('attach stream diagnostics', () => {
  it('records byte and comment timing without logging stream content', async () => {
    const stream = responseStream();
    const onEvent = subscribe();
    await vi.advanceTimersByTimeAsync(15_000);
    stream.write(': pi');
    await vi.advanceTimersByTimeAsync(1_000);
    stream.write('ng\n\n');
    await vi.advanceTimersByTimeAsync(9_000);
    stream.write('data: {"type":"private-event"}\n\n');
    await vi.advanceTimersByTimeAsync(5_000);
    stop?.();
    await vi.advanceTimersByTimeAsync(0);

    expect(start).toHaveBeenCalledTimes(1);
    expect(start).toHaveBeenCalledWith(expect.objectContaining({ reason: 'wake', stream: 'sessions' }));
    expect(onEvent).toHaveBeenCalledTimes(1);
    expect(finish).toHaveBeenCalledWith(
      'info',
      expect.objectContaining({
        outcome: 'cancelled',
        status: 200,
        stream_phase: 'read',
        last_byte_age_ms: 5_000,
        last_heartbeat_age_ms: 14_000,
      }),
    );
    const diagnostics = JSON.stringify([start.mock.calls, finish.mock.calls]);
    expect(diagnostics).not.toContain('private-event');
    expect(diagnostics).not.toContain('private-token');
    expect(diagnostics).not.toContain('private-stream');
  });

  // A proxy can end a CRLF frame in one read and send its last LF in the next.
  // The frame then waited for the next frame, up to one heartbeat later.
  it('delivers a CRLF frame at once when its last LF comes in the next read', async () => {
    const stream = responseStream();
    const onEvent = subscribe();
    await vi.advanceTimersByTimeAsync(0);
    stream.write('data: {"type":"private-event"}\r\n\r');
    stream.write('\n');
    await vi.advanceTimersByTimeAsync(0);
    expect(onEvent).toHaveBeenCalledTimes(1);
  });

  it('keeps one stream while only heartbeats arrive', async () => {
    const stream = responseStream();
    const onEvent = subscribe();
    for (let tick = 0; tick < 6; tick++) {
      await vi.advanceTimersByTimeAsync(15_000);
      stream.write(': ping\n\n');
      await vi.advanceTimersByTimeAsync(0);
    }
    expect(start).toHaveBeenCalledOnce();
    expect(onEvent).not.toHaveBeenCalled();
    expect(finish).not.toHaveBeenCalled();
  });

  it('distinguishes a stalled body from a connect timeout', async () => {
    const stream = responseStream();
    subscribe();
    await vi.advanceTimersByTimeAsync(15_000);
    stream.write(': ping\n\n');
    await vi.advanceTimersByTimeAsync(19_999);
    expect(start).toHaveBeenCalledOnce();
    expect(finish).not.toHaveBeenCalled();
    await vi.advanceTimersByTimeAsync(1);
    expect(finish).toHaveBeenCalledWith(
      'error',
      expect.objectContaining({
        outcome: 'timeout',
        status: 200,
        stream_phase: 'read',
        last_byte_age_ms: 20_000,
        last_heartbeat_age_ms: 20_000,
      }),
    );
    await vi.advanceTimersByTimeAsync(400);
    expect(start).toHaveBeenLastCalledWith(
      expect.objectContaining({ reason: 'stream_stall', attempt: 2 }),
    );
  });

  // After a sleep or a change of network, the browser hands out kept-alive connections that
  // are dead and report no error. Each one cost the full connect timeout: a return to the
  // app took 11.7 s, and 22.5 s when the next try took the next dead connection.
  describe('a try that gets no answer', () => {
    const READY = 'data: {"type":"stream.ready","stream_id":"s","epoch":"e","max_sessions":32}\n\n';
    type Try = { init: RequestInit; answer: (text: string) => void; fail: () => void };

    /** Each call of `fetch` waits until its test answers it, fails it or aborts it. */
    function tries(): Try[] {
      const made: Try[] = [];
      vi.stubGlobal('fetch', vi.fn((_url: string, init: RequestInit) => new Promise((resolve, reject) => {
        init.signal!.addEventListener('abort', () => reject(new DOMException('Aborted', 'AbortError')));
        made.push({
          init,
          answer: (text) => resolve({ ok: true, status: 200, body: new ReadableStream<Uint8Array>({
            start: (controller) => controller.enqueue(new TextEncoder().encode(text)),
          }) }),
          fail: () => reject(new TypeError('offline')),
        });
      })));
      return made;
    }

    function attach() {
      const onReady = vi.fn();
      const onError = vi.fn();
      const onEvent = vi.fn();
      const client = new GatewayClient({ url: 'https://gateway.example.com' });
      stop = client.streamAttach(onEvent, { onReady, onError });
      return { onReady, onError, onEvent };
    }

    it('keeps the first answer of a second try and gives its frames once', async () => {
      const made = tries();
      const { onReady, onError, onEvent } = attach();
      await vi.advanceTimersByTimeAsync(699);
      expect(made).toHaveLength(1);
      await vi.advanceTimersByTimeAsync(1);
      expect(made).toHaveLength(2);
      // Chromium holds an equal GET until the first one ends, unless it skips the cache.
      expect(made[1].init.cache).toBe('no-store');
      made[1].answer(`${READY}data: {"type":"fleet.changed"}\n\n`);
      await vi.advanceTimersByTimeAsync(0);
      expect(made[0].init.signal!.aborted).toBe(true);
      expect(made[1].init.signal!.aborted).toBe(false);
      // The dead connection can still answer. Nobody reads it.
      made[0].answer(`${READY}data: {"type":"fleet.changed"}\n\n`);
      await vi.advanceTimersByTimeAsync(10_000);
      expect(made).toHaveLength(2);
      expect(onReady).toHaveBeenCalledOnce();
      expect(onEvent).toHaveBeenCalledOnce();
      expect(onError).not.toHaveBeenCalled();
      expect(start).toHaveBeenCalledOnce();
      expect(finish).not.toHaveBeenCalled();
    });

    it('keeps a slow first answer and ends the try beside it', async () => {
      const made = tries();
      const { onReady, onError } = attach();
      await vi.advanceTimersByTimeAsync(900);
      expect(made).toHaveLength(2);
      made[0].answer(READY);
      await vi.advanceTimersByTimeAsync(0);
      expect(made[1].init.signal!.aborted).toBe(true);
      expect(made[0].init.signal!.aborted).toBe(false);
      await vi.advanceTimersByTimeAsync(5_000);
      expect(made).toHaveLength(2);
      expect(onReady).toHaveBeenCalledOnce();
      expect(onError).not.toHaveBeenCalled();
    });

    it('holds only a few silent tries, and all of them end at the connect timeout', async () => {
      const made = tries();
      const { onError } = attach();
      await vi.advanceTimersByTimeAsync(9_999);
      expect(made).toHaveLength(4);
      expect(onError).not.toHaveBeenCalled();
      await vi.advanceTimersByTimeAsync(1);
      expect(onError).toHaveBeenCalledOnce();
      expect(made.every(({ init }) => init.signal!.aborted)).toBe(true);
      expect(finish).toHaveBeenCalledWith('error', expect.objectContaining({ outcome: 'timeout', stream_phase: 'connect' }));
    });

    // The gateway restarts while the first try waits on a dead connection.
    it('tries again when a try beside a silent one fails', async () => {
      const made = tries();
      const { onReady, onError } = attach();
      for (let round = 1; round <= 6; round += 1) {
        await vi.advanceTimersByTimeAsync(700);
        expect(made).toHaveLength(round + 1);
        if (round < 6) made[round].fail();
      }
      made[6].answer(READY);
      await vi.advanceTimersByTimeAsync(0);
      expect(onReady).toHaveBeenCalledOnce();
      expect(onError).not.toHaveBeenCalled();
    });

    it('reports a refused first try at once, with the usual wait before the next', async () => {
      const made = tries();
      const { onError } = attach();
      await vi.advanceTimersByTimeAsync(5);
      made[0].fail();
      await vi.advanceTimersByTimeAsync(0);
      expect(onError).toHaveBeenCalledOnce();
      await vi.advanceTimersByTimeAsync(399);
      expect(made).toHaveLength(1);
      await vi.advanceTimersByTimeAsync(1);
      expect(made).toHaveLength(2);
    });

    it('ends every try when the owner closes the stream', async () => {
      const made = tries();
      attach();
      await vi.advanceTimersByTimeAsync(1_500);
      expect(made).toHaveLength(3);
      stop?.();
      await vi.advanceTimersByTimeAsync(5_000);
      expect(made).toHaveLength(3);
      expect(made.every(({ init }) => init.signal!.aborted)).toBe(true);
    });
  });

  it('records a connect timeout even when fetch ignores abort', async () => {
    vi.stubGlobal('fetch', vi.fn(() => new Promise<never>(() => {})));
    subscribe();
    await vi.advanceTimersByTimeAsync(10_400);
    expect(finish).toHaveBeenCalledWith(
      'error',
      expect.objectContaining({
        outcome: 'timeout',
        status: 0,
        stream_phase: 'connect',
        last_byte_age_ms: null,
        last_heartbeat_age_ms: null,
      }),
    );
    expect(start).toHaveBeenLastCalledWith(
      expect.objectContaining({ reason: 'connect_timeout', attempt: 2 }),
    );
  });

  it('does not count the end of a response as another byte', async () => {
    const stream = responseStream();
    subscribe();
    await vi.advanceTimersByTimeAsync(15_000);
    stream.write(': ping\n\n');
    await vi.advanceTimersByTimeAsync(5_000);
    stream.close();
    await vi.advanceTimersByTimeAsync(400);
    expect(finish).toHaveBeenCalledWith(
      'warn',
      expect.objectContaining({
        outcome: 'closed',
        last_byte_age_ms: 5_000,
        last_heartbeat_age_ms: 5_000,
      }),
    );
    expect(start).toHaveBeenLastCalledWith(expect.objectContaining({ reason: 'eof', attempt: 2 }));
  });

  it('resets the default backoff after a valid ready frame', async () => {
    const stream = new ReadableStream<Uint8Array>({
      start(controller) {
        controller.enqueue(new TextEncoder().encode('data: {"type":"stream.ready","stream_id":"s","epoch":"e","max_sessions":32}\n\n'));
        controller.close();
      },
    });
    const fetch = vi.fn<() => Promise<Response>>()
      .mockRejectedValueOnce(new TypeError('offline'))
      .mockRejectedValueOnce(new TypeError('offline'))
      .mockResolvedValueOnce({ ok: true, status: 200, body: stream } as unknown as Response)
      .mockImplementation(() => new Promise<never>(() => {}));
    vi.stubGlobal('fetch', fetch);
    subscribe();
    await vi.advanceTimersByTimeAsync(1_200);
    expect(fetch).toHaveBeenCalledTimes(3);
    await vi.advanceTimersByTimeAsync(399);
    expect(fetch).toHaveBeenCalledTimes(3);
    await vi.advanceTimersByTimeAsync(1);
    expect(fetch).toHaveBeenCalledTimes(4);
  });

  it('cancels a scheduled retry and closes once on external abort', async () => {
    const fetch = vi.fn().mockRejectedValue(new TypeError('offline'));
    vi.stubGlobal('fetch', fetch);
    const owner = new AbortController();
    const onClosed = vi.fn();
    const onError = vi.fn();
    const client = new GatewayClient({ url: 'https://gateway.example.com' });
    stop = client.streamAttach(vi.fn(), { signal: owner.signal, onClosed, onError });
    await vi.advanceTimersByTimeAsync(399);
    expect(onError).toHaveBeenCalledOnce();
    owner.abort();
    stop();
    await vi.advanceTimersByTimeAsync(10_000);
    expect(fetch).toHaveBeenCalledOnce();
    expect(onClosed).toHaveBeenCalledOnce();
  });

  it.each(['AbortError', 'NetworkError'])('handles %s when cancelling a retired reader', async (name) => {
    const warn = vi.spyOn(console, 'warn').mockImplementation(() => {});
    const error = new DOMException('reader stopped', name);
    const cancel = vi.fn(async () => { throw error; });
    const body = new ReadableStream<Uint8Array>({ cancel });
    vi.stubGlobal('fetch', async () => ({ ok: true, status: 200, body }));
    try {
      subscribe();
      await vi.advanceTimersByTimeAsync(0);
      stop?.();
      await vi.advanceTimersByTimeAsync(0);
      expect(cancel).toHaveBeenCalledOnce();
      if (name === 'AbortError') expect(warn).not.toHaveBeenCalled();
      else expect(warn).toHaveBeenCalledWith('Gateway attach reader cancellation failed', error);
    } finally {
      warn.mockRestore();
    }
  });

  it('releases the old reader without waiting for a stuck cancel', async () => {
    const cancel = vi.fn(() => new Promise<never>(() => {}));
    const body = new ReadableStream<Uint8Array>({
      start(controller) {
        controller.enqueue(new TextEncoder().encode('data: {"type":"stream.ready","stream_id":"s","epoch":"e","max_sessions":32}\n\n'));
      },
      cancel,
    });
    const fetch = vi.fn<() => Promise<Response>>()
      .mockResolvedValueOnce({ ok: true, status: 200, body } as unknown as Response)
      .mockImplementation(() => new Promise<never>(() => {}));
    vi.stubGlobal('fetch', fetch);
    const onEvent = subscribe();
    await vi.advanceTimersByTimeAsync(20_400);
    expect(cancel).toHaveBeenCalledOnce();
    expect(body.locked).toBe(false);
    expect(fetch).toHaveBeenCalledTimes(2);
    expect(onEvent).not.toHaveBeenCalled();
  });

  it.each(['http_error', 'network_error'] as const)('names retries after %s', async (reason) => {
    vi.stubGlobal(
      'fetch',
      vi.fn(async () => {
        if (reason === 'network_error') throw new TypeError('network unavailable');
        return { ok: false, status: 503, body: null };
      }),
    );
    subscribe();
    await vi.advanceTimersByTimeAsync(400);
    expect(start).toHaveBeenLastCalledWith(expect.objectContaining({ reason, attempt: 2 }));
  });
});

it('does not log the control route capability', async () => {
  vi.stubGlobal('fetch', vi.fn(async () => Response.json({ attached: [], detached: [], missing: [] })));
  const client = new GatewayClient({ url: 'https://gateway.example.com' });
  await client.updateAttach('private-stream', { attach: [], detach: [] });
  expect(start).toHaveBeenCalledWith(expect.objectContaining({ path: '/v1/attach/:stream_id' }));
  expect(JSON.stringify([start.mock.calls, finish.mock.calls])).not.toContain('private-stream');
});


it.each([401, 403, 426])('reports HTTP %i from attach to the access or upgrade listener', async (status) => {
  const fetch = vi.fn(async () => new Response(null, { status }));
  vi.stubGlobal('fetch', fetch);
  const access = vi.fn();
  const upgrade = vi.fn();
  const offAccess = onGatewayUnauthorized(access);
  const offUpgrade = onGatewayIncompatible(upgrade);
  const client = new GatewayClient({ url: 'https://gateway.example.com' });
  try {
    stop = client.streamAttach(vi.fn());
    await vi.advanceTimersByTimeAsync(120_000);
    expect(fetch).toHaveBeenCalledOnce();
    await expect(client.updateAttach('stream', { attach: [], detach: [] })).rejects.toMatchObject({ status });
    expect(access).toHaveBeenCalledTimes(status === 426 ? 0 : 2);
    expect(upgrade).toHaveBeenCalledTimes(status === 426 ? 2 : 0);
  } finally {
    offAccess();
    offUpgrade();
  }
});
