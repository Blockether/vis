import type { SessionAttachCursor } from './wire.generated';
import { retryColdRead, type SessionSubscriptionHub } from './subscriptions';
import type { SessionAttached, SseEvent } from './types';
import type { ViewEvent } from './view';

/** Read on a cold attach. Apply new view changes over an in-flight read. */
export function watchViewSnapshot<Row, Change extends ViewEvent>({ hub, sid, read, apply, observe, receive, publish, reset, provesView, readReset }: {
  hub: SessionSubscriptionHub;
  sid: string;
  read: (signal: AbortSignal) => Promise<Row[]>;
  readReset?: (event: SessionAttached, signal: AbortSignal) => Promise<{ rows: Row[]; floor: SessionAttachCursor }>;
  apply: (rows: Row[], event: Change) => Row[];
  observe?: (event: SseEvent) => void;
  receive: (event: SseEvent) => void;
  publish: (rows: Row[]) => void;
  reset?: () => void;
  provesView?: (rows: Row[], id: string, type: string) => boolean;
}) {
  let pending: { controller: AbortController; events: Change[] } | undefined;
  let dirty = false;
  let stopped = false;
  const reload = (finishCold?: (ok: boolean) => void, event?: SessionAttached) => {
    if (stopped) return;
    if (pending) {
      dirty = true;
      return;
    }
    const request = { controller: new AbortController(), events: [] as Change[] };
    const recovery = hub.recovery?.(sid);
    const covered = new Set(recovery?.elisions((item) => !!item.viewId && item.type.startsWith('view.')));
    let applied = false;
    pending = request;
    const { signal } = request.controller;
    const work = event && readReset ? readReset(event, signal)
      : retryColdRead(signal, async () => ({ rows: await read(signal), floor: undefined }), !!finishCold);
    void work.then((answer) => {
      if (!answer || signal.aborted) return;
      const { floor, rows } = answer;
      const later = floor && floor.epoch === event?.epoch
        ? request.events.filter((change) => change.seq === undefined || change.seq > floor.cursor)
        : request.events;
      const next = later.reduce(apply, rows);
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
      if (event.reset) {
        pending?.controller.abort();
        pending = undefined;
        dirty = false;
        reset?.();
        reload(hub.recovery?.(sid)?.coldRead(), event);
      }
    } else {
      receive(event);
    }
  }, !readReset);
  return {
    reload,
    note(event: Change) { pending?.events.push(event); },
    get isReading() { return !!pending; },
    stop() {
      stopped = true;
      pending?.controller.abort();
      stop();
    },
  };
}
