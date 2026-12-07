import { vi } from 'vitest';
import type { AttachControl, AttachControlResult, GatewayClient, StreamReady } from './gateway';
import type { SessionAttached, SseEvent } from './types';

export function attached(sid: string, fields: Partial<SessionAttached> = {}): SessionAttached {
  return { type: 'session.attached', session_id: sid, attach_id: 1, epoch: 'epoch-1', seq: 0,
    reset: true, is_live: !!fields.turn, turn: null, ...fields };
}

/** A controllable gateway for tests of the real hub. */
export function attachTransport(extra: Partial<GatewayClient> = {}, options: { autoAttach?: boolean; maxSessions?: number } = {}) {
  const streams: {
    ready: StreamReady; stop: ReturnType<typeof vi.fn>;
    emit: (event: SseEvent) => void; lose: () => void; open: (epoch?: string) => void;
  }[] = [];
  const streamAttach: GatewayClient['streamAttach'] = (emit, callbacks) => {
    let controller = new AbortController();
    const ready: StreamReady = { type: 'stream.ready', stream_id: `stream-${streams.length + 1}`,
      epoch: 'epoch-1', max_sessions: options.maxSessions ?? 32 };
    const stop = vi.fn(() => controller.abort());
    const open = (epoch = ready.epoch) => {
      controller = new AbortController();
      ready.epoch = epoch;
      callbacks?.onReady?.({ ...ready }, controller.signal);
    };
    const lose = () => {
      controller.abort();
      callbacks?.onError?.(new Error('Stream closed'));
    };
    streams.push({ emit, ready, stop, open, lose });
    open();
    return stop;
  };
  const updateAttach = vi.fn(async (id: string, body: AttachControl, _signal?: AbortSignal): Promise<AttachControlResult> => {
    const stream = streams.find((one) => one.ready.stream_id === id);
    if (options.autoAttach && stream) {
      for (const { session_id, attach_id } of body.attach) stream.emit(attached(session_id, { attach_id, epoch: stream.ready.epoch }));
    }
    return { attached: body.attach, detached: body.detach, missing: [] };
  });
  const sendAttach: GatewayClient['updateAttach'] = async (id, prepare, signal) => {
    const body = typeof prepare === 'function' ? prepare() : prepare;
    if (body) return updateAttach(id, body, signal);
  };
  const methods = { streamAttach, updateAttach: sendAttach, settingsChanged: vi.fn(), extensionsReloaded: vi.fn(), forgetDeletedSession: vi.fn() };
  const client = { base: 'https://attach.example.com', ...methods, ...extra } as unknown as GatewayClient;
  return { client, streams, control: updateAttach, methods };
}
