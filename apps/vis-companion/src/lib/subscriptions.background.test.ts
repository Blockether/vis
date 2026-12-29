// @vitest-environment jsdom
import { ReadableStream } from 'node:stream/web';
import { TextEncoder } from 'node:util';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { mockGateway } from '../test-gateway';

import type { AttachRequest } from './wire.generated';
import { attached, attachTransport } from './attach-test-fixture';
import type { SseEvent } from './types';
import { sseEvent } from '../test-events';

const native = vi.hoisted(() => new Map<string, (state?: { isActive: boolean }) => void>());

vi.mock('@capacitor/app', () => ({
  App: {
    addListener: (event: string, listener: (state?: { isActive: boolean }) => void) => {
      native.set(event, listener);
      return Promise.resolve({ remove: () => void native.delete(event) });
    },
  },
}));

beforeEach(() => {
  vi.useFakeTimers();
  native.clear();
});

afterEach(() => {
  vi.useRealTimers();
  vi.resetModules();
});

// A WebView fetch can stay open when the OS pauses the app.
it('retires the stream before suspension and opens one stream after resume', async () => {
  const { SessionSubscriptionHub } = await import('./subscriptions');
  const t = attachTransport({}, { autoAttach: true });
  const hub = new SessionSubscriptionHub(t.client);
  try {
    hub.subscribeSession('session-1', vi.fn());
    hub.subscribeFleet(vi.fn());
    expect(t.streams).toHaveLength(1);
    native.get('appStateChange')?.({ isActive: false });
    expect(t.streams[0].stop).toHaveBeenCalledOnce();
    await vi.advanceTimersByTimeAsync(30_000);
    expect(t.streams).toHaveLength(1);
    native.get('appStateChange')?.({ isActive: true });
    await vi.advanceTimersByTimeAsync(250);
    expect(t.streams).toHaveLength(2);
    expect(t.streams[1].stop).not.toHaveBeenCalled();
  } finally { hub.dispose(); }
});

it('takes a missed completion after a silent foreground freeze', async () => {
  const { GatewayClient } = await import('./gateway');
  const { SessionSubscriptionHub } = await import('./subscriptions');
  const controls: Required<AttachRequest>[] = [];
  const attempts: { signal: AbortSignal; send: (event: SseEvent) => void }[] = [];
  mockGateway({
    updateAttach: ({ body }) => {
      const control = body as Required<AttachRequest>;
      controls.push(control);
      return { attached: control.attach, detached: control.detach, missing: [] };
    },
    streamAttach: ({ init }) => new Response(new ReadableStream<Uint8Array>({
      start(controller) {
        const send = (event: SseEvent) => controller.enqueue(new TextEncoder().encode(`data: ${JSON.stringify(event)}\n\n`));
        attempts.push({ signal: init.signal!, send });
        send(sseEvent('stream.ready', { stream_id: `stream-${attempts.length}`, epoch: 'epoch-1', max_sessions: 32 }));
      },
    }) as unknown as BodyInit),
  });
  const hub = new SessionSubscriptionHub(new GatewayClient({ url: 'https://gateway.example.com', token: 'test' }));
  try {
    const listener = vi.fn();
    hub.subscribeSession('session-1', listener);
    await vi.advanceTimersByTimeAsync(0);
    attempts[0].send(attached('session-1', { seq: 10 }));
    await vi.advanceTimersByTimeAsync(0);
    vi.setSystemTime(Date.now() + 300_000);
    await vi.advanceTimersByTimeAsync(6_000);
    expect(attempts[0].signal.aborted).toBe(true);
    expect(attempts).toHaveLength(2);
    expect(controls[1].attach).toEqual([{ session_id: 'session-1', attach_id: 1, after: 10, epoch: 'epoch-1' }]);
    const complete = sseEvent('turn.completed', { session_id: 'session-1', turn_id: 'turn-1', seq: 11 });
    attempts[1].send(attached('session-1', { seq: 11, reset: false, missed: [complete] }));
    await vi.advanceTimersByTimeAsync(0);
    expect(listener.mock.calls.map(([event]) => event.type)).toEqual(['session.attached', 'turn.completed', 'session.attached']);
  } finally {
    hub.dispose();
    await vi.advanceTimersByTimeAsync(0);
    vi.unstubAllGlobals();
  }
});
