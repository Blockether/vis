import { startTransition, useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { isAppSurfaceSetting } from './app-surfaces';
import { onSettingChange, type GatewayClient } from './gateway';
import { applyLiveViewEvent, isLiveViewEvent, liveViewFromWire, type LiveView as LiveViewModel } from './live-view';
import { useVisitState } from './review-memory';
import type { SessionSubscriptionHub } from './subscriptions';
import type { SseEvent } from './types';
import { VIEW_CLOSE_EVENT, VIEW_OPEN_EVENT, VIEW_PATCH_EVENT } from './view';
import { watchViewSnapshot } from './view-snapshot';

/**
 * Every live view this session is showing, kept current.
 *
 * Read the view list on a cold attach. The three events
 * fold into it as they arrive — the same two doors the parked-form dialog uses,
 * for the same reason: a phone woken by a push never saw the frames that opened
 * the view it is about to paint.
 *
 * A snapshot describes the moment the gateway answered, so the events that arrive
 * while it is in flight are folded OVER it, never a reason to drop it. A running
 * watch patches every few seconds, and a dropped snapshot left the panel empty
 * until the next view opened. A patch that names a view this panel never mounted
 * means its open was missed, so it reads the snapshot again.
 *
 * A HOOK rather than the panel's own state, because an open view is not only a
 * panel: the running row above the transcript stops saying "Vis is thinking"
 * and names what is on screen instead, and both must read one list.
 */
/** Waits between rereads of a closed view's record: reads at 0, 0.25, 1, 3 and 8 s. */
const RECORD_REREAD_MS = [250, 750, 2_000, 5_000];

type ReadFiledRecord = (viewId: string, turnId: string | undefined, signal: AbortSignal, seq?: number) => Promise<boolean>;

/** A resumed attach can spend the next retry before its timer expires. */
function filedRecordReader(sid: string, readRecord?: ReadFiledRecord) {
  const pending = new Map<string, { retry: () => void; stop: () => void }>();
  /** Reads that found the record or used all retries; only a reset reads them again. */
  const settledKeys = new Set<string>();
  let controller = new AbortController();
  return {
    read(viewId: string, turnId: string, seq?: number) {
      if (!readRecord) return;
      const key = JSON.stringify([sid, viewId, turnId, seq]);
      if (settledKeys.has(key)) return;
      const held = pending.get(key);
      if (held) {
        held.retry();
        return;
      }
      const { signal } = controller;
      let timer: ReturnType<typeof setTimeout> | undefined;
      let step = 0;
      const stop = () => {
        clearTimeout(timer);
        timer = undefined;
      };
      const retry = () => {
        if (timer === undefined) return;
        stop();
        void attempt();
      };
      const attempt = async () => {
        const found = await readRecord(viewId, turnId, signal, seq).catch(() => false);
        if (signal.aborted) return;
        if (found || step === RECORD_REREAD_MS.length) {
          settledKeys.add(key);
          pending.delete(key);
        } else timer = setTimeout(retry, RECORD_REREAD_MS[step++]);
      };
      pending.set(key, { retry, stop });
      void attempt();
    },
    retryFailed() {
      for (const read of pending.values()) read.retry();
    },
    reset() {
      controller.abort();
      for (const read of pending.values()) read.stop();
      pending.clear();
      settledKeys.clear();
      controller = new AbortController();
    },
  };
}


/** An app stays in the menu after it closes; an Activity does not. */
function applySessionViewEvent(views: LiveViewModel[], event: SseEvent): LiveViewModel[] {
  if (event.type === VIEW_CLOSE_EVENT && views.some((view) => view.id === event.view_id && view.placement === 'attachment')) {
    return views.map((view) => view.id === event.view_id ? { ...view, is_closed: true } : view);
  }
  return applyLiveViewEvent(views, event);
}

/** Keep a menu's last known apps while its one session snapshot loads. */
export function useSessionAppList(client: GatewayClient, sid: string, views: LiveViewModel[], isLoaded: boolean): LiveViewModel[] {
  const apps = useMemo(() => views.filter((view) => view.placement === 'attachment'), [views]);
  const [cached, remember] = useVisitState<LiveViewModel[]>(client.base ? JSON.stringify([client.base, sid, 'acknowledged-apps']) : null, []);
  useEffect(() => {
    if (isLoaded) remember(apps);
  }, [apps, isLoaded, remember]);
  return isLoaded ? apps : cached;
}

const NO_SESSION_VIEWS: LiveViewModel[] = [];

export function useLiveViews(
  client: GatewayClient,
  subscriptions: SessionSubscriptionHub,
  sid: string,
  /** Read the record of a closed view; answer true once the transcript shows it. */
  onRecordFiled?: ReadFiledRecord,
  onRead?: () => void,
  withSessionOpen = false,
): LiveViewModel[] {
  const [picture, setPicture] = useState<{ client: GatewayClient; sid: string; views: LiveViewModel[] }>();
  const views = picture?.client === client && picture.sid === sid ? picture.views : NO_SESSION_VIEWS;
  const setViews = useCallback((next: LiveViewModel[] | ((rows: LiveViewModel[]) => LiveViewModel[])) => {
    setPicture((current) => ({ client, sid, views: typeof next === 'function'
      ? next(current?.client === client && current.sid === sid ? current.views : NO_SESSION_VIEWS)
      : next }));
  }, [client, sid]);
  const reloadRef = useRef<(() => void) | null>(null);

  useEffect(() => {
    const controller = new AbortController();
    const mounted = new Map<string, LiveViewModel['placement']>();
    const recordRefreshTimers = new Set<ReturnType<typeof setTimeout>>();
    const filedRecords = filedRecordReader(sid, onRecordFiled);
    let patchTimer: ReturnType<typeof setTimeout> | null = null;
    let pendingPatches: SseEvent[] = [];
    const flushPatches = () => {
      if (patchTimer !== null) clearTimeout(patchTimer);
      patchTimer = null;
      if (pendingPatches.length === 0) return;
      const batch = pendingPatches;
      pendingPatches = [];
      // Activity is informative, not input-critical. Let elapsed clocks, touch and
      // streamed prose interrupt this render instead of waiting behind a large table.
      startTransition(() => {
        setViews((current) => batch.reduce(applySessionViewEvent, current));
      });
    };
    const revealRecord = (viewId: string, turnId?: string | null, seq?: number) => {
      if (!onRecordFiled || !viewId || turnId === null) return;
      if (turnId !== undefined) {
        filedRecords.read(viewId, turnId, seq);
        return;
      }
      // A close on the gateway thread files into the running block's collector
      // immediately, but that collector reaches the persisted iteration only when
      // the block returns. The close frame can therefore beat one transcript read.
      // Re-read across that short handoff so the settled picture gives way to
      // the durable transcript record without a manual refresh, and stop at the
      // first read that shows it: each read is a whole transcript page.
      let step = 0;
      const attempt = async () => {
        if (controller.signal.aborted) return;
        const shown = await onRecordFiled(viewId, undefined, controller.signal).catch(() => false);
        if (controller.signal.aborted || shown === true || step >= RECORD_REREAD_MS.length) return;
        const delay = RECORD_REREAD_MS[step];
        step += 1;
        const timer = setTimeout(() => {
          recordRefreshTimers.delete(timer);
          void attempt();
        }, delay);
        recordRefreshTimers.add(timer);
      };
      void attempt();
    };
    const receive = (event: SseEvent) => {
      if (event.type === 'event.elided') {
        const type = event.event_type;
        if (type === 'view.open' || type === 'view.patch' || type === 'view.close') {
          flushPatches();
          snapshot.reload();
          if (type === 'view.close' && typeof event.view_id === 'string') revealRecord(event.view_id);
        }
        return;
      }
      if (!isLiveViewEvent(event)) return;
      const viewId = typeof event.view_id === 'string' ? event.view_id : '';
      if (event.type === VIEW_OPEN_EVENT) {
        const opened = liveViewFromWire(event.view);
        if (opened) mounted.set(opened.id, opened.placement);
      } else if (event.type === VIEW_PATCH_EVENT && viewId && !mounted.has(viewId) && !snapshot.isReading) {
        snapshot.reload();
      }
      snapshot.note(event);
      if (event.type === VIEW_PATCH_EVENT) {
        pendingPatches.push(event);
        // Activity can emit much faster than WKWebView can paint. Fold a burst in
        // memory and give React one picture, leaving the clock and touch handling
        // enough main-thread time to move independently.
        if (patchTimer === null) patchTimer = setTimeout(flushPatches, 80);
        return;
      }
      flushPatches();
      setViews((current) => applySessionViewEvent(current, event));
      if (event.type === VIEW_CLOSE_EVENT) {
        if (mounted.get(viewId) === 'attachment') snapshot.reload();
        mounted.delete(viewId);
        const result = event.result as { artifact_id?: unknown } | undefined;
        if (event.record_turn_id === undefined && result?.artifact_id) revealRecord(viewId);
      }
    };
    const snapshot = watchViewSnapshot({ hub: subscriptions, sid, read: (signal) => client.liveViews(sid, signal),
      readReset: withSessionOpen ? async (event, signal) => {
        const opened = await client.sessionOpen(sid, event, signal);
        return { rows: opened.liveViews, floor: opened.attach };
      } : undefined,
      provesView: (rows, id, type) => rows.some((row) => row.id === id && !row.is_summary &&
        (type !== VIEW_CLOSE_EVENT || row.is_closed === true)),
      reset: () => {
        if (patchTimer !== null) clearTimeout(patchTimer);
        patchTimer = null;
        pendingPatches = [];
        mounted.clear();
        setViews(NO_SESSION_VIEWS);
        filedRecords.reset();
      },
      observe: (event) => {
        if (event.type === 'session.attached' && event.reset === false) {
          filedRecords.retryFailed();
        } else if (event.type === VIEW_CLOSE_EVENT && isLiveViewEvent(event)
          && typeof event.view_id === 'string' && typeof event.record_turn_id === 'string') {
          revealRecord(event.view_id, event.record_turn_id, event.seq);
        }
      },
      apply: applySessionViewEvent, receive, publish: (open) => {
        flushPatches();
        mounted.clear();
        for (const view of open) mounted.set(view.id, view.placement);
        setViews(open);
        onRead?.();
      },
    });
    reloadRef.current = snapshot.reload;
    const stopSettings = onSettingChange(client.base, (updated) => {
      if (isAppSurfaceSetting(updated.id)) snapshot.reload();
    });
    return () => {
      controller.abort();
      filedRecords.reset();
      reloadRef.current = null;
      snapshot.stop();
      stopSettings();
      if (patchTimer !== null) clearTimeout(patchTimer);
      pendingPatches = [];
      for (const timer of recordRefreshTimers) clearTimeout(timer);
    };
  }, [client, sid, subscriptions, onRecordFiled, onRead, setViews, withSessionOpen]);

  // A patch frame that skipped a seq means frames were LOST — the coalescing
  // window states the range it stands for precisely so this is knowable. The
  // picture is behind, so it is RE-READ rather than patched further: a table
  // quietly missing a row is the failure this whole numbering exists to catch.
  const isStale = views.some((view) => view.is_stale === true);
  useEffect(() => {
    if (isStale) reloadRef.current?.();
  }, [isStale]);

  return views;
}

/** One session snapshot provides both the active Views and the app menu. */
export function useSessionViews(client: GatewayClient, sid: string, hub: SessionSubscriptionHub, onRecordFiled: Parameters<typeof useLiveViews>[3], withSessionOpen = false) {
  const key = JSON.stringify([client.base, sid]);
  const [readKey, setReadKey] = useState('');
  const isAppsRead = readKey === key;
  const onRead = useCallback(() => setReadKey(key), [key]);
  const views = useLiveViews(client, hub, sid, onRecordFiled, onRead, withSessionOpen);
  return {
    isAppsRead,
    sessionLiveViews: useMemo(() => views.filter((view) => !view.is_closed), [views]),
    sessionAppViews: useSessionAppList(client, sid, views, isAppsRead),
  };
}
