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
    await vi.advanceTimersByTimeAsync(44_999);
    expect(start).toHaveBeenCalledOnce();
    expect(finish).not.toHaveBeenCalled();
    await vi.advanceTimersByTimeAsync(1);
    expect(finish).toHaveBeenCalledWith(
      'error',
      expect.objectContaining({
        outcome: 'timeout',
        status: 200,
        stream_phase: 'read',
        last_byte_age_ms: 45_000,
        last_heartbeat_age_ms: 45_000,
      }),
    );
    await vi.advanceTimersByTimeAsync(400);
    expect(start).toHaveBeenLastCalledWith(
      expect.objectContaining({ reason: 'stream_stall', attempt: 2 }),
    );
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
