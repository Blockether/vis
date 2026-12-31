import { useCallback, useEffect, useEffectEvent, useMemo, useState } from 'react';
import {
  APP_REVEAL_WAIT_MS, pickedSessionApp, revealedApp, sessionApps, type AppReveal,
} from '@/lib/app-surfaces';
import { canOpenApp } from '@/lib/app-view';
import { composerComments, type ComposerComment } from '@/lib/composer-comments';
import { fileFolders } from '@/lib/file-folders';
import { useMediaMatch } from '@/lib/fit-rows';
import type { GatewayClient } from '@/lib/gateway';
import { livePlacement, type LiveView } from '@/lib/live-view';
import { requestBrowserReview } from '@/lib/browser-review';
import type { ComposerPaste } from '@/lib/paste';
import { useVisitState } from '@/lib/review-memory';
import { useSessionViews } from '@/lib/session-views';
import { appIconName } from '@/lib/view';
import type { HeldStep } from '@/lib/types';
import { transcriptShowsRecord } from './filed-views';
import type { SessionParts } from './model';
import { rowId } from './turn-data';

export function useSessionSurfaces({
  route: { client, subscriptions, sid },
  conversation: { setFiledViews },
  turnState: { turnsRef },
  transcriptHistory: { loadTranscript },
}: Pick<SessionParts, 'route' | 'conversation' | 'turnState' | 'transcriptHistory'>) {
  // Activity is transcript-native, like in the TUI. Resolve its live picture before
  // building either row owner so optimistic and persisted handoff paints one slot.
  const revealFiledLiveRecord = useCallback(
    async (viewId: string, turnId: string | undefined, signal: AbortSignal, seq = -1) => {
      if (!turnId) return transcriptShowsRecord(turnsRef.current, viewId)
        || transcriptShowsRecord(await loadTranscript(undefined, signal), viewId);
      const findRecord = (steps: HeldStep[] | undefined) =>
        steps?.find((step) => step.attachments?.some((entry) => entry.view_id === viewId));
      const shown = findRecord(turnsRef.current.find((row) => rowId(row) === turnId)?.steps);
      // Read after the close commit, not the steps held before it.
      const filed = shown ?? findRecord(await client.sessionTranscript(sid).readAll(turnId, signal).catch(() => undefined));
      if (signal.aborted) return false;
      const step = filed ?? findRecord((await loadTranscript(undefined, signal))
        ?.find((row) => rowId(row) === turnId)?.steps);
      if (!step || signal.aborted) return false;
      const record = { viewId, turnId, seq, step };
      setFiledViews((current) => {
        const records = new Map(current?.client === client && current.sid === sid ? current.records : undefined);
        if ((records.get(viewId)?.seq ?? -Infinity) >= seq) return current;
        records.set(viewId, record);
        return { client, sid, records };
      });
      return true;
    },
    [client, sid, loadTranscript, turnsRef, setFiledViews],
  );
  const { sessionLiveViews, sessionAppViews, isAppsRead } = useSessionViews(client, sid, subscriptions, revealFiledLiveRecord, true);
  // Comments that were sent or removed stay hidden until the gateway's list shows the change.
  const [hiddenComments, setHiddenComments] = useState<{
    views: readonly LiveView[];
    keys: ReadonlySet<string>;
  } | null>(null);

  /** Hide `comments` until the list of apps changes: the gateway removes them. */
  function hideComments(comments: readonly ComposerComment[]) {
    setHiddenComments({
      views: sessionLiveViews,
      keys: new Set(comments.map((comment) => comment.key)),
    });
  }
  const pendingComments = useMemo(() => {
    const all = composerComments(sessionLiveViews);
    return hiddenComments?.views === sessionLiveViews
      ? all.filter((comment) => !hiddenComments.keys.has(comment.key))
      : all;
  }, [sessionLiveViews, hiddenComments]);

  return { sessionLiveViews, sessionAppViews, isAppsRead, setHiddenComments, hideComments, pendingComments };
}

export function useAppViews({
  route: { client, sid },
  conversation: { session },
  readStatus: { isActive },
  sessionSurfaces: { sessionLiveViews },
}: Pick<SessionParts, 'route' | 'conversation' | 'readStatus' | 'sessionSurfaces'>) {
  // An inline view stands in its turn. A panel view stands beside the transcript.
  const liveViews = useMemo(
    () => sessionLiveViews.filter((view) => livePlacement(view) === 'inline'),
    [sessionLiveViews],
  );
  // The turn also gets the open apps: its step lists one before the block ends (#429).
  const traceViews = useMemo(
    () => sessionLiveViews.filter((view) => livePlacement(view) !== 'panel'),
    [sessionLiveViews],
  );
  const panelViews = useMemo(
    () => sessionLiveViews.filter((view) => livePlacement(view) === 'panel'),
    [sessionLiveViews],
  );
  // A tablet or a desk docks the panel beside the transcript. A phone opens it as a sheet.
  const docksPanel = useMediaMatch('(min-width: 48rem)');
  // Let the transcript paint first. A quick switch never starts a directory read.
  useEffect(() => {
    if (!isActive || !session?.root) return;
    const timer = setTimeout(() => {
      void fileFolders(client).read(sid, false, '.').catch(() => {});
    }, 250);
    return () => clearTimeout(timer);
  }, [client, sid, isActive, session?.root]);
  const panelKey = JSON.stringify([client.base, sid, 'sidebar']);
  const [sideTab, setSideTab] = useVisitState(`${panelKey}:tab`, 'files');
  const [panelChoice, setPanelChoice] = useVisitState<boolean | null>(`${panelKey}:open`, null);
  const [backgroundPanel, setBackgroundPanel] = useState<{ id: string; press: number }>();

  return {
    liveViews, traceViews, panelViews, docksPanel, panelKey, sideTab, setSideTab, panelChoice,
    setPanelChoice, backgroundPanel, setBackgroundPanel,
  };
}

export function useAppPicker({
  route: { client, sid },
  draftAttachments: { setComposerNotice },
  sessionSurfaces: { sessionAppViews, isAppsRead },
  appViews: { docksPanel },
}: Pick<SessionParts, 'route' | 'draftAttachments' | 'sessionSurfaces' | 'appViews'>) {
  // The session apps of the header menu. The list follows settings, so a saved app
  // setting moves an opened app or takes it out.
  const listedApps = useMemo(() => sessionApps(sessionAppViews), [sessionAppViews]);
  const [appsAsked, setAppsAsked] = useState(0);
  const [launchers, setLaunchers] = useState<Awaited<ReturnType<GatewayClient['sessionAppLaunchers']>>>([]);
  const refreshAppLaunchers = useCallback((signal?: AbortSignal) => {
    // Discovery is optional; the menu still lists open Views.
    return client.sessionAppLaunchers?.(sid, signal).then((apps) => {
      if (!signal?.aborted) setLaunchers(apps);
    }).catch(() => undefined);
  }, [client, sid]);
  useEffect(() => {
    const controller = new AbortController();
    void refreshAppLaunchers(controller.signal);
    return () => controller.abort();
  }, [refreshAppLaunchers]);
  const launcherItems = launchers.map((app) => ({
    ...app, id: app.view_id ?? JSON.stringify([app.extension, app.key]), icon: app.icon == null ? undefined : appIconName(app.icon),
  }));
  const menuApps = [
    ...listedApps.filter((view) => !launcherItems.some((app) => app.id === view.id)),
    ...launcherItems.filter((app) => !app.view_id || listedApps.some((view) => view.id === app.view_id)
      || !sessionAppViews.some((view) => view.id === app.view_id)),
  ];
  const appKey = JSON.stringify([client.base, sid, 'picked-app']);
  const [savedAppId, rememberApp] = useVisitState<string | null>(appKey, null);
  // Only restore an app that is still available. After a press it stays open
  // even when it disconnects.
  const [selection, selectApp] = useState({ key: appKey, id: savedAppId, restoring: !!savedAppId });
  const setPickedAppId = useCallback((id: string | null) => {
    selectApp({ key: appKey, id, restoring: false });
  }, [appKey]);
  if (selection.key !== appKey) {
    selectApp({ key: appKey, id: savedAppId, restoring: !!savedAppId });
  } else if (selection.restoring) {
    const restored = sessionAppViews.find((one) => one.id === selection.id);
    if (restored && !canOpenApp(restored)) setPickedAppId(null);
    else if (isAppsRead) setPickedAppId(selection.id);
  }
  useEffect(() => {
    rememberApp(selection.id);
  }, [rememberApp, selection.id]);
  const pickedApp = pickedSessionApp(sessionAppViews, selection.id, docksPanel);
  // A press opens only an app that can open. An open app stays open when it disconnects.
  const openApp = useCallback(
    (id: string) => {
      const app = launcherItems.find((one) => one.id === id);
      if (app) {
        void client.launchSessionApp(sid, app.extension, app.key).then(({ view_id }) => {
          setLaunchers((rows) => rows.map((row) => row.key === app.key && row.extension === app.extension
            ? { ...row, view_id } : row));
          setPickedAppId(view_id);
        }).catch((cause: Error) => setComposerNotice(cause.message));
        return;
      }
      const view = sessionAppViews.find((one) => one.id === id);
      if (view && canOpenApp(view)) setPickedAppId(id);
    },
    [client, sid, launcherItems, sessionAppViews, setPickedAppId, setComposerNotice],
  );
  // A press that reveals another app shows it once its owner opens it, or gives up.
  // The deadline is set at the press: app patches change the list often, and they
  // must not extend the wait.
  const [reveal, setReveal] = useState<(AppReveal & { until: number }) | null>(null);
  const revealApp = useCallback(
    (asked: AppReveal) => setReveal({ ...asked, until: Date.now() + APP_REVEAL_WAIT_MS }),
    [],
  );
  const shownApp = reveal && revealedApp(listedApps, reveal);
  if (shownApp) {
    setPickedAppId(shownApp);
    setReveal(null);
  }
  useEffect(() => {
    if (!reveal) return;
    const timer = setTimeout(() => setReveal(null), Math.max(0, reveal.until - Date.now()));
    return () => clearTimeout(timer);
  }, [reveal]);

  return {
    appsAsked, setAppsAsked, refreshAppLaunchers, menuApps, setPickedAppId, pickedApp, openApp, revealApp,
  };
}

export function useReviewPanel({
  route: { client, sid },
  conversation: { session },
  readStatus: { isActive },
  appViews: { panelViews, docksPanel, sideTab, setSideTab, panelChoice, setPanelChoice },
  appPicker: { setPickedAppId, pickedApp },
}: Pick<SessionParts, 'route' | 'conversation' | 'readStatus' | 'appViews' | 'appPicker'>) {
  const reviewAvailable = !client.isMember && !!session && session.agent?.role !== 'subagent';
  const isPanelOpen = (panelChoice ?? (docksPanel && panelViews.length > 0)) && pickedApp?.slot !== 'sidebar';
  const selectedTab = panelChoice === null && panelViews.length > 0 ? 'live' : sideTab;
  const [reviewTarget, setReviewTarget] = useState<{ path: string; handled: () => void }>();
  const openReviewPath = useCallback((path: string) => {
    setPickedAppId(null);
    setPanelChoice(true);
    setSideTab('review');
    setReviewTarget({ path, handled: () => setReviewTarget(undefined) });
  }, [setPickedAppId, setPanelChoice, setSideTab]);
  function openBrowserComments(paste: ComposerPaste) {
    if (!requestBrowserReview(client.base, sid, session?.space_ids, paste)) return false;
    setPickedAppId(null);
    setSideTab('browser');
    setPanelChoice(true);
    return true;
  }
  const toggleReview = useCallback(() => {
    if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
    setPanelChoice(!(isPanelOpen && selectedTab === 'review'));
    setSideTab('review');
  }, [pickedApp?.slot, setPickedAppId, isPanelOpen, selectedTab, setPanelChoice, setSideTab]);
  const reviewShortcut = useEffectEvent(toggleReview);
  useEffect(() => {
    if (!reviewAvailable || !isActive) return;
    const onReviewKey = (event: KeyboardEvent) => {
      if (event.defaultPrevented || event.isComposing || event.repeat || event.altKey || event.shiftKey) return;
      if (!(event.metaKey || event.ctrlKey) || event.key.toLowerCase() !== 'd') return;
      event.preventDefault();
      reviewShortcut();
    };
    window.addEventListener('keydown', onReviewKey);
    return () => window.removeEventListener('keydown', onReviewKey);
  }, [reviewAvailable, isActive]);

  return { reviewAvailable, isPanelOpen, selectedTab, reviewTarget, openReviewPath, openBrowserComments };
}
