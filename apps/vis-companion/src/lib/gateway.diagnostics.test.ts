// @vitest-environment jsdom
import { beforeEach, describe, expect, it, vi } from 'vitest';

const finishRequestDiagnostic = vi.hoisted(() => vi.fn());
const startGatewayRequestDiagnostic = vi.hoisted(() =>
  vi.fn(() => ({ request_id: 'req-test', finish: finishRequestDiagnostic })),
);
vi.mock('./diagnostics', () => ({ startGatewayRequestDiagnostic }));

import { mockGateway, reply, ROUTES, type RouteName } from '../test-gateway';
import { GatewayClient, GatewayError } from './gateway';

const conn = { url: 'https://gateway.example.com', token: 'private-token' };

/** The path of a route as sent. The session id is already encoded. */
const pathOf = (route: RouteName, sid = '') => ROUTES[route].split(' ')[1]!.replace(':sid', sid);

describe('gateway request diagnostics', () => {
  beforeEach(() => {
    startGatewayRequestDiagnostic.mockClear();
    finishRequestDiagnostic.mockClear();
  });

  it('records an explicit session id without credentials or payloads', async () => {
    mockGateway({ deleteSession: { deleted: true } });

    await new GatewayClient(conn).deleteSession('session /42');

    expect(startGatewayRequestDiagnostic).toHaveBeenCalledWith({
      gateway: 'https://gateway.example.com',
      method: 'DELETE',
      path: pathOf('deleteSession', 'session%20%2F42'),
      session_id: 'session /42',
      transport: 'fetch',
    });
    expect(finishRequestDiagnostic).toHaveBeenCalledWith('info', {
      outcome: 'success',
      status: 200,
    });
    const serialized = JSON.stringify([
      startGatewayRequestDiagnostic.mock.calls,
      finishRequestDiagnostic.mock.calls,
    ]);
    expect(serialized).not.toContain('private-token');
    expect(serialized).not.toContain('deleted');
  });

  it('times a fully consumed binary response without logging its request body', async () => {
    mockGateway({ speakInSession: new Response(new Uint8Array([1, 2, 3]), { status: 200 }) });

    const result = await new GatewayClient(conn).speakText('session-audio', 'private spoken text');

    expect(result.size).toBe(3);
    expect(startGatewayRequestDiagnostic).toHaveBeenCalledWith({
      gateway: 'https://gateway.example.com',
      method: 'POST',
      path: pathOf('speakInSession', 'session-audio'),
      session_id: 'session-audio',
      transport: 'fetch',
    });
    expect(finishRequestDiagnostic).toHaveBeenCalledWith('info', {
      outcome: 'success',
      status: 200,
    });
    expect(JSON.stringify(startGatewayRequestDiagnostic.mock.calls)).not.toContain(
      'private spoken text',
    );
  });

  it('preserves exact transcript text while recording its session request', async () => {
    mockGateway({ transcriptMarkdown: new Response('123', { status: 200 }) });

    const markdown = await new GatewayClient(conn).transcriptMd('session-md');

    expect(markdown).toBe('123');
    expect(startGatewayRequestDiagnostic).toHaveBeenCalledWith({
      gateway: 'https://gateway.example.com',
      method: 'GET',
      path: pathOf('transcriptMarkdown', 'session-md'),
      session_id: 'session-md',
      transport: 'fetch',
    });
    expect(finishRequestDiagnostic).toHaveBeenCalledWith('info', {
      outcome: 'success',
      status: 200,
    });
  });

  it('identifies the attach stream and records its cancellation', async () => {
    mockGateway({
      streamAttach: ({ init: { signal } }) =>
        new Promise<Response>((_resolve, reject) => {
          signal?.addEventListener(
            'abort',
            () => reject(signal.reason ?? new DOMException('Aborted', 'AbortError')),
            { once: true },
          );
        }),
    });
    const stop = new GatewayClient(conn).streamAttach(() => undefined);

    await vi.waitFor(() =>
      expect(startGatewayRequestDiagnostic).toHaveBeenCalledWith({
        gateway: 'https://gateway.example.com',
        method: 'GET',
        path: pathOf('streamAttach'),
        transport: 'sse',
        stream: 'sessions',
        attempt: 1,
        reason: 'subscribe',
      }),
    );
    stop();
    await vi.waitFor(() =>
      expect(finishRequestDiagnostic).toHaveBeenCalledWith(
        'info',
        expect.objectContaining({ outcome: 'cancelled', status: 0 }),
      ),
    );
  });

  it('records failed HTTP exchanges before surfacing the gateway error', async () => {
    mockGateway({
      status: reply(503, { error: { type: 'unavailable', message: 'the gateway is unavailable' } }),
    });

    await expect(new GatewayClient(conn).status()).rejects.toBeInstanceOf(GatewayError);
    expect(finishRequestDiagnostic).toHaveBeenCalledWith('error', {
      status: 503,
      outcome: 'http_error',
      error: 'HTTP 503',
    });
    expect(JSON.stringify(finishRequestDiagnostic.mock.calls)).not.toContain('unavailable');
  });

  it('shows a folder refusal from a gateway without public error markers', async () => {
    mockGateway({
      createDirectory: reply(404, { error: { type: 'not-a-directory', message: 'no such directory' } }),
    });
    await expect(new GatewayClient(conn).createDirectory('/gone', 'new')).rejects.toThrow('no such directory');
  });

  it('does not repeat credentials from a malformed gateway address', async () => {
    vi.stubGlobal(
      'fetch',
      vi.fn(async () => {
        throw new Error('offline');
      }),
    );

    await expect(
      new GatewayClient({ url: 'not-a-url?token=address-private' }).status(),
    ).rejects.toBeInstanceOf(GatewayError);

    expect(startGatewayRequestDiagnostic).toHaveBeenCalledWith(
      expect.objectContaining({ gateway: 'invalid gateway' }),
    );
    expect(JSON.stringify(startGatewayRequestDiagnostic.mock.calls)).not.toContain(
      'address-private',
    );
  });
});
