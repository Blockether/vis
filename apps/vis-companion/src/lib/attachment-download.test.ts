// A produced picture is IMMUTABLE and downloading it is the expensive part, but
// the app kept its artifacts in a bounded map of object URLs in memory alone: a
// re-entered session, a re-opened app, or simply scrolling past a figure and
// back re-fetched the very same bytes over the phone's connection. These pin the
// three tiers of `GatewayClient.attachmentUrl` — this document's object URL, the
// bytes this DEVICE has, then and only then the gateway — so an artifact the
// device has already seen is never downloaded twice.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { gatewayCall, mockGateway } from '../test-gateway';
import type { GatewayConn } from './types';
import { clearAttachmentCache } from './attachment-cache';
import {
  installFakeCacheStorage,
  installFakeObjectUrls,
  uninstallFakeCacheStorage,
  type FakeObjectUrls,
} from './attachment-cache.fixture';

// Same reason as `gateway-providers.test.ts`: `gateway.ts` arms timers and reads
// storage at import time, so the browser shims exist BEFORE the dynamic import.
const memory = new Map<string, string>();
Object.defineProperty(globalThis, 'localStorage', {
  configurable: true,
  value: {
    getItem: (key: string) => memory.get(key) ?? null,
    setItem: (key: string, value: string) => void memory.set(key, String(value)),
    removeItem: (key: string) => void memory.delete(key),
    clear: () => memory.clear(),
    key: () => null,
    length: 0,
  },
});
(globalThis as { window?: unknown }).window ??= globalThis;

const { GatewayClient } = await import('./gateway');

const CONN = {
  id: 'gw',
  name: 'workstation',
  url: 'http://gateway.example.com:7777',
  token: 'secret',
} as unknown as GatewayConn;

/** Every request the gateway was actually asked for, in order. */
let asked: string[] = [];
let auth: string[] = [];
let urls: FakeObjectUrls;

/** A gateway that always has the artifact, and counts who asks. */
function serve(size = 1024, status = 200): void {
  globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
    asked.push(String(input));
    auth.push(String(new Headers(init?.headers).get('authorization')));
    return new Response(new Uint8Array(size).fill(9), {
      status,
      headers: { 'Content-Type': 'image/png' },
    });
  }) as typeof fetch;
}

beforeEach(async () => {
  installFakeCacheStorage();
  urls = installFakeObjectUrls();
  await clearAttachmentCache();
  asked = [];
  auth = [];
  serve();
});

afterEach(() => {
  vi.useRealTimers();
  uninstallFakeCacheStorage();
});

/** A gateway whose artifact arrives as `parts` pieces of 1 MiB, one each `everyMs`. */
function serveSlowly(parts: number, everyMs: number): void {
  globalThis.fetch = (async () => {
    let sent = 0;
    const body = new ReadableStream<Uint8Array>({
      pull: (controller) =>
        new Promise<void>((resolve) => {
          setTimeout(() => {
            if (sent < parts) controller.enqueue(new Uint8Array(1024 * 1024));
            else controller.close();
            sent += 1;
            resolve();
          }, everyMs);
        }),
    });
    return new Response(body, { headers: { 'Content-Type': 'video/mp4' } });
  }) as typeof fetch;
}

describe('downloading one produced artifact', () => {
  it('gives legacy WAV downloads an audio type without retyping other RIFF files', async () => {
    globalThis.fetch = async (input) => new Response(gatewayCall(input).params.idx === '0' ? 'RIFF1234WAVE' : 'RIFF1234WEBP', {
      headers: { 'Content-Type': 'application/octet-stream' },
    });
    const client = new GatewayClient(CONN);
    expect((await client.attachmentBlob('s1', 'i1', 0)).type).toBe('audio/wav');
    expect((await client.attachmentBlob('s1', 'i1', 1)).type).toBe('application/octet-stream');
  });

  it('asks the endpoint the descriptors index, with the bearer it demands', async () => {
    const gateway = mockGateway({ attachment: new Response(new Uint8Array(8), { headers: { 'Content-Type': 'image/png' } }) });
    const client = new GatewayClient(CONN);
    await client.attachmentUrl('s 1', 'i/1', 3);

    const asked = { route: 'attachment', params: { sid: 's 1', iid: 'i/1', idx: '3' } };
    expect(gateway.calls).toMatchObject([asked]);
    expect(gateway.calls[0]?.headers.get('Authorization')).toBe('Bearer secret');
    expect(gatewayCall(client.attachmentEndpoint('s 1', 'i/1', 3))).toMatchObject({ ...asked, origin: CONN.url });
  });

  it('downloads it ONCE per document, however many tiles ask', async () => {
    const client = new GatewayClient(CONN);
    const [first, second] = await Promise.all([
      client.attachmentUrl('s1', 'i1', 0),
      client.attachmentUrl('s1', 'i1', 0),
    ]);
    const third = await client.attachmentUrl('s1', 'i1', 0);

    expect(asked).toHaveLength(1);
    expect(second).toBe(first);
    expect(third).toBe(first);
  });
  it('hands text readers the retained Blob without another request', async () => {
    const client = new GatewayClient(CONN);
    const [url, blob] = await Promise.all([
      client.attachmentUrl('s1', 'i1', 0),
      client.attachmentBlob('s1', 'i1', 0),
    ]);

    expect(asked).toHaveLength(1);
    expect(blob.size).toBe(1024);
    expect(urls.sizeOf(url)).toBe(blob.size);
  });
  it('never downloads it again on a device that already has the bytes', async () => {
    // The second client is the app re-opened, or the session re-entered: a new
    // document, an empty memory tier, the SAME immutable artifact.
    await new GatewayClient(CONN).attachmentUrl('s1', 'i1', 0);
    expect(asked).toHaveLength(1);

    const revisit = await new GatewayClient(CONN).attachmentUrl('s1', 'i1', 0);
    expect(asked).toHaveLength(1);
    // Same bytes, freshly wrapped for this document.
    expect(urls.sizeOf(revisit)).toBe(1024);
  });

  it('does not remember a failure as an answer', async () => {
    serve(0, 503);
    const client = new GatewayClient(CONN);
    await expect(client.attachmentUrl('s1', 'i1', 0)).rejects.toThrow('503');

    serve(2048);
    expect(urls.sizeOf(await client.attachmentUrl('s1', 'i1', 0))).toBe(2048);
    expect(asked).toHaveLength(2);
  });

  it('waits for bytes whose descriptor arrived before its durable row', async () => {
    let responses = 0;
    globalThis.fetch = (async () => {
      responses += 1;
      return responses === 1
        ? new Response(null, { status: 404 })
        : new Response(new Uint8Array(14791), {
            status: 200,
            headers: { 'Content-Type': 'image/png' },
          });
    }) as typeof fetch;

    const client = new GatewayClient(CONN);
    expect(urls.sizeOf(await client.attachmentUrl('s1', 'landing', 0))).toBe(14791);
    expect(responses).toBe(2);
  });

  it('paints even when the device refuses to keep anything', async () => {
    // Private window, quota exceeded, no `caches` at all: the picture still
    // arrives, it is simply fetched again next time.
    uninstallFakeCacheStorage();
    const client = new GatewayClient(CONN);
    expect(urls.sizeOf(await client.attachmentUrl('s1', 'i1', 0))).toBe(1024);
    expect(urls.sizeOf(await new GatewayClient(CONN).attachmentUrl('s1', 'i1', 0))).toBe(1024);
    expect(asked).toHaveLength(2);
  });
});

describe('the memory tier', () => {
  it('lets go of the oldest object URLs instead of growing without end', async () => {
    // Every live entry pins fully DECODED bytes for the lifetime of the
    // document — the exact memory curve iOS answers by killing the webview.
    const client = new GatewayClient(CONN);
    for (let index = 0; index < 30; index += 1) {
      await client.attachmentUrl('s1', 'i1', index);
    }

    expect(urls.made).toHaveLength(30);
    expect(urls.revoked).toEqual(urls.made.slice(0, 6));
  });

  it('costs a revoked picture a decode, never another download', async () => {
    const client = new GatewayClient(CONN);
    for (let index = 0; index < 30; index += 1) {
      await client.attachmentUrl('s1', 'i1', index);
    }
    const before = asked.length;

    // Scrolling back to the first figure: its object URL is long gone, but the
    // bytes are still on this device.
    expect(urls.sizeOf(await client.attachmentUrl('s1', 'i1', 0))).toBe(1024);
    expect(asked).toHaveLength(before);
  });
});

// Each fast visit to a session kept its files in memory for the life of the app.
it('gives back bytes that the device reads for a tile that is gone', async () => {
  await new GatewayClient(CONN).attachmentUrl('s1', 'i1', 0);
  const store = installFakeCacheStorage();
  const bytes = new Response(new Uint8Array(1024), { headers: { 'Content-Type': 'image/png' } });
  let read!: (hit: Response) => void;
  store.match = (request) => String(request).endsWith('/0')
    ? new Promise((resolve) => { read = resolve; }) : Promise.resolve(undefined);
  globalThis.fetch = () => new Promise(() => {});
  const client = new GatewayClient(CONN);
  const show = (index: number) => {
    const leave = client.retainAttachment('s1', 'i1', index);
    client.attachmentUrl('s1', 'i1', index).catch(() => {});
    return leave;
  };
  const leave = show(0);
  await vi.waitFor(() => expect(read).toBeDefined());
  leave();
  const others = [1, 2, 3].map(show);
  await new Promise((resolve) => setTimeout(resolve, 0));
  read(bytes);
  await vi.waitFor(() => expect(urls.made).toHaveLength(2));
  await vi.waitFor(() => expect(urls.revoked).toEqual([urls.made[1]]));
  for (const end of others) end();
});

describe('the time limit of one artifact download', () => {
  // The limit was 30 s for the whole download: a 30 MB video needed 1 MB/s.
  it('gives a large artifact the time that its bytes need', async () => {
    vi.useFakeTimers();
    serveSlowly(12, 4_000);

    const outcome = new GatewayClient(CONN).attachmentBlob('s1', 'i1', 0).then(
      (blob) => blob.size,
      (error: Error) => error.message,
    );
    await vi.advanceTimersByTimeAsync(60_000);

    expect(await outcome).toBe(12 * 1024 * 1024);
  });

  it('stops a download that is slower than the lowest speed', async () => {
    vi.useFakeTimers();
    serveSlowly(12, 20_000);

    const outcome = new GatewayClient(CONN).attachmentBlob('s1', 'i1', 0).then(
      (blob) => blob.size,
      (error: Error) => error.message,
    );
    await vi.advanceTimersByTimeAsync(120_000);

    expect(await outcome).toBe('attachment download timed out');
  });
});
