import type { SessionSubscriptionHub } from './subscriptions';
import type { SseEvent } from './types';

/** Read on a cold attach. Apply new view changes over an in-flight read. */
export function watchViewSnapshot<Row>({ hub, sid, read, apply, observe, receive, publish, reset }: {
  hub: SessionSubscriptionHub;
  sid: string;
  read: (signal: AbortSignal) => Promise<Row[]>;
  apply: (rows: Row[], event: SseEvent) => Row[];
  observe?: (event: SseEvent) => void;
  receive: (event: SseEvent) => void;
  publish: (rows: Row[]) => void;
  reset?: () => void;
}) {
  let pending: { controller: AbortController; events: SseEvent[] } | undefined;
  let dirty = false;
  let stopped = false;
  const reload = () => {
    if (stopped) return;
    if (pending) {
      dirty = true;
      return;
    }
    const request = { controller: new AbortController(), events: [] as SseEvent[] };
    pending = request;
    void read(request.controller.signal).then((rows) => {
      if (!request.controller.signal.aborted) publish(request.events.reduce(apply, rows));
    }).catch(() => undefined).finally(() => {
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
        reload();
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
