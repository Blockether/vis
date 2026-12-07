import { retryColdRead, type SessionSubscriptionHub } from './subscriptions';
import type { SseEvent } from './types';

/** Read on a cold attach. Apply new view changes over an in-flight read. */
export function watchViewSnapshot<Row>({ hub, sid, read, apply, observe, receive, publish, reset, provesView }: {
  hub: SessionSubscriptionHub;
  sid: string;
  read: (signal: AbortSignal) => Promise<Row[]>;
  apply: (rows: Row[], event: SseEvent) => Row[];
  observe?: (event: SseEvent) => void;
  receive: (event: SseEvent) => void;
  publish: (rows: Row[]) => void;
  reset?: () => void;
  provesView?: (rows: Row[], id: string, type: string) => boolean;
}) {
  let pending: { controller: AbortController; events: SseEvent[] } | undefined;
  let dirty = false;
  let stopped = false;
  const reload = (finishCold?: (ok: boolean) => void) => {
    if (stopped) return;
    if (pending) {
      dirty = true;
      return;
    }
    const request = { controller: new AbortController(), events: [] as SseEvent[] };
    const recovery = hub.recovery?.(sid);
    const covered = new Set(recovery?.elisions((item) => !!item.viewId && item.type.startsWith('view.')));
    let applied = false;
    pending = request;
    const { signal } = request.controller;
    void retryColdRead(signal, () => read(signal), !!finishCold).then((rows) => {
      if (!rows || signal.aborted) return;
      const next = request.events.reduce(apply, rows);
      publish(next);
      if (provesView) recovery?.proveElisions((item) => covered.has(item) && provesView(next, item.viewId!, item.type));
      applied = true;
    }).catch(() => undefined).finally(() => {
      finishCold?.(applied);
      if (pending !== request) return;
      pending = undefined;
      if (dirty) {
        dirty = false;
        reload();
      }
    });
  };
  const stop = hub.subscribeSession(sid, (event) => {
    observe?.(event);
    if (event.type === 'session.attached') {
      if (event.reset === true) {
        pending?.controller.abort();
        pending = undefined;
        dirty = false;
        reset?.();
        reload(hub.recovery?.(sid)?.coldRead());
      }
    } else {
      receive(event);
    }
  });
  return {
    reload,
    note(event: SseEvent) { pending?.events.push(event); },
    get isReading() { return !!pending; },
    stop() {
      stopped = true;
      pending?.controller.abort();
      stop();
    },
  };
}
