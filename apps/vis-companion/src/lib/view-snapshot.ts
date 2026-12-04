import type { SessionSubscriptionHub } from './subscriptions';
import type { SseEvent } from './types';

// Give a new stream time to set its cursor before reading the view list. A snapshot
// still works when the stream is unavailable or behind a buffering proxy.
const INITIAL_READY_WAIT_MS = 250;

/** Read on mount and reconnect. Fold live events over one in-flight snapshot. */
export function watchViewSnapshot<Row>({ hub, sid, read, apply, observe, receive, publish, onRewind, keepFirstRead = false }: {
  hub: SessionSubscriptionHub;
  sid: string;
  read: (signal: AbortSignal) => Promise<Row[]>;
  apply: (rows: Row[], event: SseEvent) => Row[];
  /** Handle effects the list snapshot cannot replace, including during replay. */
  observe?: (event: SseEvent) => void;
  receive: (event: SseEvent) => void;
  publish: (rows: Row[]) => void;
  onRewind?: () => void;
  keepFirstRead?: boolean;
}) {
  const controller = new AbortController();
  let journal: SseEvent[] | undefined;
  let dirty = false;
  let isLoaded = false;
  let readyCursor = hub.deliveredSessionSeq?.(sid) ?? -1;
  let streamEpoch = 0;
  let snapshotCursor = -1;
  let timer: ReturnType<typeof setTimeout> | undefined;
  const reload = () => {
    clearTimeout(timer);
    timer = undefined;
    if (journal) {
      dirty = true;
      return;
    }
    const events: SseEvent[] = [];
    const cursor = readyCursor;
    const epoch = streamEpoch;
    journal = events;
    void read(controller.signal).then((rows) => {
      if (controller.signal.aborted || epoch !== streamEpoch || (dirty && (isLoaded || !keepFirstRead))) return;
      // A read started after ready covers the frames through its resume cursor.
      // Keep the first good picture even if a reconnect asks for another read.
      snapshotCursor = cursor;
      isLoaded = true;
      publish(events.reduce((current, event) =>
        typeof event.seq === 'number' && event.seq <= cursor ? current : apply(current, event), rows));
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
    if (event.type === 'subscription.ready') {
      const cursor = event.tasks_seq ?? event.cursor;
      if (typeof cursor === 'number') readyCursor = Math.max(readyCursor, cursor);
      observe?.(event);
      reload();
    } else {
      if (event.type === 'event.elided' && event.event_type === 'replay'
        && typeof event.cursor === 'number' && event.cursor < Math.max(readyCursor, snapshotCursor)) {
        // A restarted gateway can issue lower cursors. An in-flight read from
        // before that rewind must not set the cursor back to the old epoch.
        readyCursor = snapshotCursor = event.cursor;
        streamEpoch++;
        onRewind?.();
      }
      observe?.(event);
      if (typeof event.seq !== 'number' || event.seq > snapshotCursor || event.type === 'event.elided') receive(event);
      if (typeof event.seq === 'number' && event.type !== 'event.elided') readyCursor = Math.max(readyCursor, event.seq);
    }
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
