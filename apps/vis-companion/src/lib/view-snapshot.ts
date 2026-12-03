import type { SessionSubscriptionHub } from './subscriptions';
import type { SseEvent } from './types';

// Give a new stream time to set its cursor before reading the view list. A snapshot
// still works when the stream is unavailable or behind a buffering proxy.
const INITIAL_READY_WAIT_MS = 250;

/** Read on mount and reconnect. Fold live events over one in-flight snapshot. */
export function watchViewSnapshot<Row>({ hub, sid, read, apply, receive, publish }: {
  hub: SessionSubscriptionHub;
  sid: string;
  read: (signal: AbortSignal) => Promise<Row[]>;
  apply: (rows: Row[], event: SseEvent) => Row[];
  receive: (event: SseEvent) => void;
  publish: (rows: Row[]) => void;
}) {
  const controller = new AbortController();
  let journal: SseEvent[] | undefined;
  let dirty = false;
  let timer: ReturnType<typeof setTimeout> | undefined;
  const reload = () => {
    clearTimeout(timer);
    timer = undefined;
    if (journal) {
      dirty = true;
      return;
    }
    const events: SseEvent[] = [];
    journal = events;
    void read(controller.signal).then((rows) => {
      if (!controller.signal.aborted && !dirty) publish(events.reduce(apply, rows));
    }).catch(() => undefined).finally(() => {
      journal = undefined;
      if (!controller.signal.aborted && dirty) {
        dirty = false;
        reload();
      }
    });
  };
  const note = (event: SseEvent) => journal?.push(event);
  const stop = hub.subscribeSession(sid, (event) => {
    if (event.type === 'subscription.ready' && !event.is_repair) reload();
    else receive(event);
  }, { replay: false, onAwaitReady: () => { timer = setTimeout(reload, INITIAL_READY_WAIT_MS); } });
  if (!timer && !journal) reload();
  return {
    reload, note,
    get isReading() { return !!journal; },
    stop() {
      clearTimeout(timer);
      controller.abort();
      stop();
    },
  };
}
