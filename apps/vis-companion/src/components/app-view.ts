import { createContext, useCallback, useEffect, useRef, useState } from 'react';
import { runAppAction, type AppActionResult } from '../lib/app-actions';
import { foldAppEvent, isAppAway, newerAppView, withSubmission } from '../lib/app-view';
import { onSettingChange, type GatewayClient } from '../lib/gateway';
import { isAppSurfaceSetting, type AppReveal } from '../lib/app-surfaces';
import { foldGlobalAppView } from '../lib/global-apps';
import { isLiveViewEvent, type LiveView as LiveViewModel } from '../lib/live-view';
import { retryColdRead, type SessionSubscriptionHub } from '../lib/subscriptions';
import type { SseEvent } from '../lib/types';
import { VIEW_PATCH_EVENT } from '../lib/view';
import { useVisitState } from '../lib/review-memory';
import type { ViewOperatorAction } from '../lib/wire.generated';

/** The open apps of the session, with their surfaces, for the rows of the transcript. */
export const SessionAppViewsContext = createContext<readonly LiveViewModel[]>([]);

/**
 * True after the session read its app list in this mount. A restored app waits for
 * this read, because the held list can be old. Outside a session nothing reads it.
 */
export const SessionAppsReadContext = createContext(true);

/** Show the app that a press asked for (view.json `reveals`). Absent: nothing shows it. */
export const AppRevealContext = createContext<((reveal: AppReveal) => void) | null>(null);

/** Read the app again this long after an acknowledged action that no patch followed. */
export const APP_ECHO_WAIT_MS = 1500;

export interface AppViewState {
  view: LiveViewModel | null;
  /** The first read failed and no picture is held. */
  isMissing: boolean;
  /** Read the app again from the gateway. */
  reread: () => void;
  /** Send one action and fold its answer in. */
  act: (action: ViewOperatorAction) => Promise<AppActionResult>;
  /** The owner of the app is away and the open brings it back. */
  isAway: boolean;
  /** The host refused to bring the owner back. */
  isConnectRefused: boolean;
}

/**
 * The live state of one app. It reads the app once, folds the events of its
 * view, reads it again after a missed patch, a close or a reconnect, and
 * reads it again when an acknowledged action brings no patch.
 */
export function useAppView(
  client: GatewayClient,
  /** The session of the app, or `null` for a global app. */
  sid: string | null,
  viewId: string,
  hub: SessionSubscriptionHub | null,
  onView?: (view: LiveViewModel) => void,
): AppViewState {
  const [view, setView] = useVisitState<LiveViewModel | null>(
    client.base ? JSON.stringify([client.base, sid, viewId, 'acknowledged-view']) : null,
    null,
  );
  const [isMissing, setMissing] = useState(false);
  const viewRef = useRef<LiveViewModel | null>(view);
  const reading = useRef<AbortController | null>(null);
  // An event asked for a read while one was in flight: read once more after it.
  // A whole read wins over a read of the missed frames.
  const again = useRef<'whole' | 'frames' | null>(null);
  // Actions go to the owner one at a time, in the order the human made them: the
  // `change` of a field that loses focus reaches the owner before the click that
  // took the focus away.
  const sending = useRef<Promise<unknown> | null>(null);
  const echo = useRef<ReturnType<typeof setTimeout> | null>(null);

  const commit = useCallback((next: LiveViewModel | null) => {
    viewRef.current = next;
    setView(next);
    if (next) onView?.(next);
  }, [setView, onView]);

  // With `isFramesOnly`, the read asks for the frames that the held view missed.
  // Only a whole read brings what no patch carries: the close and the surfaces.
  const read = useCallback((isFramesOnly: boolean, finishCold?: (ok: boolean) => void) => {
    const start = (isFramesOnly: boolean, finish?: (ok: boolean) => void) => {
      reading.current?.abort();
      const controller = new AbortController();
      reading.current = controller;
      again.current = null;
      const held = isFramesOnly ? viewRef.current : null;
      const recovery = sid === null ? undefined : hub?.recovery?.(sid);
      const covered = new Set(recovery?.elisions((item) => item.viewId === viewId && item.type.startsWith('view.')));
      let applied = false;
      const { signal } = controller;
      const readView = () => sid === null ? client.globalApp(viewId, signal, held) : client.liveView(sid, viewId, signal, held);
      (finish ? retryColdRead(signal, readView) : readView())
        .then((read) => {
          if (controller.signal.aborted) return;
          if (!read) {
            if (!viewRef.current) setMissing(true);
            return;
          }
          setMissing(false);
          commit(newerAppView(viewRef.current, read));
          if (!isFramesOnly) recovery?.proveElisions((item) => covered.has(item));
          applied = true;
        })
        .catch((error: unknown) => {
          if (controller.signal.aborted) return;
          console.warn('app attachment: read failed', viewId, error);
          if (!viewRef.current) setMissing(true);
        })
        .finally(() => {
          finish?.(applied);
          if (reading.current !== controller) return;
          reading.current = null;
          if (again.current) start(again.current === 'frames');
        });
    };
    start(isFramesOnly, finishCold);
  }, [client, sid, viewId, commit, hub]);
  const reread = useCallback(() => read(false), [read]);

  // An event that asks for a read while one is in flight waits for it. The gateway
  // leaves out each large patch, so a stream of them must not abort every read
  // before it lands.
  const rereadAfterEvent = useCallback((isFramesOnly: boolean) => {
    if (reading.current) again.current = isFramesOnly && again.current !== 'whole' ? 'frames' : 'whole';
    else read(isFramesOnly);
  }, [read]);

  useEffect(() => {
    if (!hub || sid === null) reread();
    return () => {
      reading.current?.abort();
      if (echo.current) clearTimeout(echo.current);
    };
  }, [hub, sid, reread]);

  // A saved app setting changes where the app shows. The engine answers it on a read.
  useEffect(
    () => onSettingChange(client.base, (updated) => isAppSurfaceSetting(updated.id) && reread()),
    [client, reread],
  );

  useEffect(() => {
    if (!hub) return;
    const fold = (event: SseEvent) => {
      if (event.type === 'session.attached') {
        if (event.reset === true) {
          commit(null);
          setMissing(false);
          read(false, sid === null ? undefined : hub.recovery?.(sid)?.coldRead());
        }
        return;
      }
      if (event.type === 'stream.ready' && sid === null) {
        rereadAfterEvent(false);
        return;
      }
      if (event.type === 'event.elided' && event.view_id === viewId) {
        rereadAfterEvent(false);
        return;
      }
      const held = viewRef.current;
      if (!held) {
        if (isLiveViewEvent(event) && event.view_id === viewId) rereadAfterEvent(false);
        return;
      }
      const folded = sid === null ? foldGlobalAppView(held, event) : foldAppEvent(held, event);
      if (folded.view !== held) commit(folded.view);
      if (folded.isReread) rereadAfterEvent(event.type === VIEW_PATCH_EVENT);
    };
    return sid === null ? hub.subscribeFleet(fold) : hub.subscribeSession(sid, fold);
  }, [hub, sid, viewId, commit, read, rereadAfterEvent]);

  const act = useCallback(
    async (action: ViewOperatorAction) => {
      const run = (sending.current ?? Promise.resolve()).then(() =>
        runAppAction(() =>
          sid === null ? client.globalAppAction(viewId, action) : client.viewAction(sid, viewId, action),
        ),
      );
      sending.current = run;
      const result = await run;
      const held = viewRef.current;
      if (result.submission && held) commit(withSubmission(held, result.submission));
      if (result.status === 'disconnected' && held && held.is_disconnected !== true) {
        // The owner went away before its stale picture arrived: stop at once, then read it.
        commit({ ...held, is_disconnected: true });
        reread();
      } else if (result.status === 'conflict' || result.status === 'stale' || result.status === 'closed') {
        reread();
      } else if (result.status === 'saved' && result.seq !== undefined) {
        const seq = result.seq;
        if (echo.current) clearTimeout(echo.current);
        if (!hub) reread();
        else
          echo.current = setTimeout(() => {
            if ((viewRef.current?.seq ?? 0) < seq) reread();
          }, APP_ECHO_WAIT_MS);
      }
      return result;
    },
    [client, sid, viewId, hub, commit, reread],
  );

  // A person who opens an app whose owner is away brings the owner back: one
  // `connect` for each outage. The host answers a connected app with an acceptance.
  const isAway = view !== null && isAppAway(view);
  const [isConnectRefused, setConnectRefused] = useState(false);
  useEffect(() => {
    if (!isAway) return;
    let isCurrent = true;
    void act({ action: 'connect' }).then((result) => {
      if (!isCurrent) return;
      if (result.status === 'saved') reread();
      setConnectRefused(result.status !== 'saved');
    });
    return () => {
      isCurrent = false;
    };
  }, [isAway, act, reread]);

  return { view, isMissing, reread, act, isAway, isConnectRefused: isAway && isConnectRefused };
}
