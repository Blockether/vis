/**
 * An app attachment: a card in the transcript and the full app surface that it
 * opens in its place. The surface reads the app from the gateway, folds the session events of
 * its view and saves through `draft`, `change` and `submit` actions.
 */

import { createContext, memo, useCallback, useContext, useEffect, useMemo, useRef, useState } from 'react';

import { useAppLog } from '../hooks/useAppLog';
import { runAppAction, SendKeys, type AppActionResult, type AppActionStatus } from '../lib/app-actions';
import {
  appFallbackTitle,
  appStateWord,
  canOpenApp,
  draftAction,
  foldAppEvent,
  isAppAway,
  newerAppView,
  sendAction,
  withSubmission,
} from '../lib/app-view';
import { onSettingChange, type GatewayClient } from '../lib/gateway';
import { appFrameStep, appSurfaces, isAppSurfaceSetting, pressReveal, shownAppFrame, type AppReveal } from '../lib/app-surfaces';
import { foldGlobalAppView, globalAppStateWord } from '../lib/global-apps';
import type { HumanInputValue } from '../lib/human-input';
import { appSummary, liveViewFromWire, nestedLiveNodes, type LiveShortcut, type LiveView as LiveViewModel, type LiveNode } from '../lib/live-view';
import {
  ariaShortcut,
  isAppKeyTarget,
  legendShortcuts,
  matchShortcut,
  shortcutLabel,
  shortcutName,
} from '../lib/app-shortcuts';
import { SessionEventsContext } from '../lib/session-events';
import type { SessionSubscriptionHub } from '../lib/subscriptions';
import type { IterationAttachment, SseEvent } from '../lib/types';
import { VIEW_CLOSE_EVENT, VIEW_OPEN_EVENT, VIEW_PATCH_EVENT, type ViewAction } from '../lib/view';
import { ActionStatus, type AppNodeActions } from './AppNodes';
import { ReviewMemoryContext, ReviewPrefsContext, useReviewScroll, useVisitState } from '../lib/review-memory';
import { LiveViewPanel, RunDialog } from './LiveView';
import { AppBandMenu, AppLogPanel } from './AppLog';
import { AppIcon, ChevronIcon } from './icons';
import { BandButton, BandSlotContext, DialogFrame, DialogHeader, ExecutionAction, KeyCap, ListRow, Modal, PaneHeader, Text, closeWith } from './ui';

/** The open apps of the session, with their surfaces, for the rows of the transcript. */
export const SessionAppViewsContext = createContext<readonly LiveViewModel[]>([]);

/**
 * True after the session read its app list in this mount. A restored app waits for
 * this read, because the held list can be old. Outside a session nothing reads it.
 */
export const SessionAppsReadContext = createContext(true);

/** Show the app that a press asked for (view.json `reveals`). Absent: nothing shows it. */
export const AppRevealContext = createContext<((reveal: AppReveal) => void) | null>(null);

/**
 * The focus mark of an app row: a 2px bar in the row's own ink at its start edge.
 * The hover paper alone is too faint on the dialog paper to show the focus.
 */
const APP_ROW_FOCUS = 'focus-visible:shadow-[inset_2px_0_0_currentColor]';

/** Read the app again this long after an acknowledged action that no patch followed. */
export const APP_ECHO_WAIT_MS = 1500;

export interface AppViewState {
  view: LiveViewModel | null;
  /** The first read failed and no picture is held. */
  isMissing: boolean;
  /** Read the app again from the gateway. */
  reread: () => void;
  /** Send one action and fold its answer in. */
  act: (action: ViewAction) => Promise<AppActionResult>;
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
  }, [setView]);

  // With `isFramesOnly`, the read asks for the frames that the held view missed.
  // Only a whole read brings what no patch carries: the close and the surfaces.
  const read = useCallback((isFramesOnly: boolean) => {
    const start = (isFramesOnly: boolean) => {
      reading.current?.abort();
      const controller = new AbortController();
      reading.current = controller;
      again.current = null;
      const held = isFramesOnly ? viewRef.current : null;
      (sid === null
        ? client.globalApp(viewId, controller.signal, held)
        : client.liveView(sid, viewId, controller.signal, held)
      )
        .then((read) => {
          if (controller.signal.aborted) return;
          if (!read) {
            if (!viewRef.current) setMissing(true);
            return;
          }
          setMissing(false);
          commit(newerAppView(viewRef.current, read));
        })
        .catch((error: unknown) => {
          if (controller.signal.aborted) return;
          console.warn('app attachment: read failed', viewId, error);
          if (!viewRef.current) setMissing(true);
        })
        .finally(() => {
          if (reading.current !== controller) return;
          reading.current = null;
          if (again.current) start(again.current === 'frames');
        });
    };
    start(isFramesOnly);
  }, [client, sid, viewId, commit]);
  const reread = useCallback(() => read(false), [read]);

  // An event that asks for a read while one is in flight waits for it. The gateway
  // leaves out each large patch, so a stream of them must not abort every read
  // before it lands.
  const rereadAfterEvent = useCallback((isFramesOnly: boolean) => {
    if (reading.current) again.current = isFramesOnly && again.current !== 'whole' ? 'frames' : 'whole';
    else read(isFramesOnly);
  }, [read]);

  useEffect(() => {
    reread();
    return () => {
      reading.current?.abort();
      if (echo.current) clearTimeout(echo.current);
    };
  }, [reread]);

  // A saved app setting changes where the app shows. The engine answers it on a read.
  useEffect(
    () => onSettingChange(client.base, (updated) => isAppSurfaceSetting(updated.id) && reread()),
    [client, reread],
  );

  useEffect(() => {
    if (!hub) return;
    const fold = (event: SseEvent) => {
      const held = viewRef.current;
      if (!held) return;
      const folded = sid === null ? foldGlobalAppView(held, event) : foldAppEvent(held, event);
      if (folded.view !== held) commit(folded.view);
      if (folded.isReread) rereadAfterEvent(event.type === VIEW_PATCH_EVENT);
    };
    // A global app lives on the fleet stream, which has no replay.
    const offEvents = sid === null ? hub.subscribeFleet(fold) : hub.subscribeSession(sid, fold, { replay: false });
    let wasConnected: boolean | null = null;
    const onConnection = (connected: boolean) => {
      if (connected && wasConnected === false) reread();
      wasConnected = connected;
    };
    const offConnection = sid === null ? hub.subscribeFleetState(onConnection) : hub.subscribeConnection(onConnection);
    return () => {
      offEvents();
      offConnection();
    };
  }, [hub, sid, commit, reread, rereadAfterEvent]);

  const act = useCallback(
    async (action: ViewAction) => {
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

/** The label of node `id` in `nodes`, for the key legend. */
function nodeLabel(nodes: readonly LiveNode[], id: string): string | undefined {
  for (const node of nodes) {
    if (node.id === id) {
      if (node.type === 'button') return node.label;
      if (node.type === 'card') return node.title;
      return node.label;
    }
    const found = nodeLabel(nestedLiveNodes(node), id);
    if (found !== undefined) return found;
  }
  return undefined;
}

/** The field errors after one `change` answer: a refusal sets the error of its input, an acceptance clears it. */
function withFieldError(
  held: Readonly<Record<string, string>>,
  nodeId: string,
  result: AppActionResult,
): Readonly<Record<string, string>> {
  if (result.status === 'invalid') {
    const message = result.errors?.[nodeId] ?? 'Not valid';
    return held[nodeId] === message ? held : { ...held, [nodeId]: message };
  }
  if (result.status !== 'saved' || !(nodeId in held)) return held;
  const { [nodeId]: _cleared, ...rest } = held;
  void _cleared;
  return rest;
}

/** The most key actions that wait for the owner at one time. More presses are dropped. */
export const APP_KEY_QUEUE = 8;

/** How long a pressed key stays lit in the legend. */
const KEY_FLASH_MS = 180;

/**
 * The key legend of an app. Each entry is also a button, so a touch screen without
 * keys can press every shortcut. A key of a shown button or card is on that node instead.
 */
function KeyLegend({
  shortcuts,
  nodes,
  lit,
  onPress,
}: {
  shortcuts: readonly LiveShortcut[];
  nodes: readonly LiveNode[];
  lit: string | null;
  onPress: (shortcut: LiveShortcut) => void;
}) {
  return (
    // A phone scrolls the row sideways. Each entry is a whole 44px box there,
    // because a scroller clips an invisible reach that stands outside it.
    <div
      role="toolbar"
      aria-label="App keys"
      className="-mx-4 -my-2 flex flex-nowrap gap-x-1 overflow-x-auto px-3 [scrollbar-width:none] sm:flex-wrap sm:overflow-x-visible mouse:gap-x-3 mouse:gap-y-2 mouse:px-4 mouse:py-2"
    >
      {shortcuts.map((shortcut) => {
        const label = shortcutLabel(shortcut, shortcut.node_id ? nodeLabel(nodes, shortcut.node_id) : undefined);
        return (
          <button
            key={shortcut.key}
            type="button"
            // The cap is decorative, so the name says the key: `Next, key n`.
            aria-label={shortcutName(shortcut, label)}
            aria-keyshortcuts={ariaShortcut(shortcut.key)}
            data-shortcut-key={shortcut.key}
            // A finger gets a whole 44px box; a mouse gets a 20px face in a wrapped row.
            className={`inline-flex h-11 min-h-11 min-w-11 shrink-0 items-center justify-center gap-1.5 whitespace-nowrap px-1.5 font-mono text-meta font-bold normal-case tracking-normal transition-colors duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none mouse:-mx-1 mouse:h-5 mouse:min-h-5 mouse:min-w-0 mouse:px-1 ${
              lit === shortcut.key ? 'text-accent-ink' : 'text-dialog-hint hover:text-white'
            }`}
            onClick={() => onPress(shortcut)}
          >
            <KeyCap keyName={shortcut.key} isLit={lit === shortcut.key} />
            <span>{label}</span>
          </button>
        );
      })}
    </div>
  );
}

/**
 * The app icon in a dark dialog band. The band stretches its cells to its height, so the
 * icon centres itself and keeps the band's leading inset (user report: it stood in the
 * top-left corner, half out of the dialog).
 */
const BAND_ICON = 'ml-3 size-4 shrink-0 self-center sm:ml-4';

/**
 * The icon of an app with its connection as one dot, as a chat app shows presence:
 * green while the app is live, red when it is closed, archived or away. `state` is
 * the state word, empty for a live app; no dot before the app is read.
 */
function AppMark({ icon, state, className }: { icon?: LiveViewModel['icon']; state?: string; className: string }) {
  return (
    <span className={`relative grid place-items-center ${className}`}>
      <AppIcon name={icon} className="size-full" />
      {state !== undefined && (
        <span
          role="img"
          aria-label={state || 'Connected'}
          title={state || 'Connected'}
          data-app-dot={state ? 'off' : 'on'}
          className={`absolute -bottom-0.5 -right-0.5 size-[7px] rounded-full ring-2 ring-panel ${state ? 'bg-err-ink' : 'bg-ok-ink'}`}
        />
      )}
    </span>
  );
}

/**
 * The opened app: its title in a band and its nodes in the shared renderer.
 * In the transcript it opens in place of its row (`isInline`); the Artifacts
 * sheet opens it in the session dialog.
 */
export function AppSurface({
  client,
  sid,
  viewId,
  fallbackTitle,
  isInline = false,
  isPane = false,
  closeLabel,
  backLabel,
  onFullScreen,
  onView,
  onClose,
}: {
  client: GatewayClient;
  /** The session of the app, or `null` for a global app, which opens over the whole shell. */
  sid: string | null;
  viewId: string;
  fallbackTitle: string;
  /** Open in the transcript, where the row was, not in a dialog. */
  isInline?: boolean;
  /** Fill the box that holds it: the side panel or the chat area. */
  isPane?: boolean;
  /** The name of the way out, when it is not "Close app <title>". */
  closeLabel?: string;
  /** Lead the band with a Back control of this name instead of a close at its end. */
  backLabel?: string;
  /** Offer a Full screen control that opens the same app in the session dialog. */
  onFullScreen?: () => void;
  /** Hear each new picture of the app, for example to learn its surfaces. */
  onView?: (view: LiveViewModel) => void;
  onClose: () => void;
}) {
  const hub = useContext(SessionEventsContext);
  const revealApp = useContext(AppRevealContext);
  const { view, isMissing, act, isAway, isConnectRefused } = useAppView(client, sid, viewId, hub);
  useEffect(() => {
    if (view) onView?.(view);
  }, [view, onView]);
  const isFramed = isInline || isPane;
  const buttonKeys = useRef(new Map<string, SendKeys>());
  const [formStatus, setFormStatus] = useState<AppActionStatus>('idle');
  const [fieldErrors, setFieldErrors] = useState<Readonly<Record<string, string>>>({});
  const [lit, setLit] = useState<string | null>(null);
  const surface = useRef<HTMLDivElement | null>(null);
  const memoryKey = JSON.stringify([client.base, sid, viewId]);
  // A view id is new at each open; the app key names the same app again.
  const prefsKey = view?.key ? JSON.stringify([client.base, sid, view.key]) : null;
  const rememberScroll = useReviewScroll(memoryKey, surface, view !== null);
  const keyQueue = useRef<{ tail: Promise<unknown>; waiting: number }>({ tail: Promise.resolve(), waiting: 0 });
  const isReadOnly = !view || view.is_closed === true || view.is_disconnected === true;
  // A refusal from before the outage is old news when the app takes actions again.
  const [wasReadOnly, setWasReadOnly] = useState(isReadOnly);
  if (wasReadOnly !== isReadOnly) {
    setWasReadOnly(isReadOnly);
    if (!isReadOnly) setFormStatus('idle');
  }
  const shortcuts = useMemo(() => (isReadOnly ? [] : (view?.shortcuts ?? [])), [isReadOnly, view?.shortcuts]);

  const actions = useMemo<AppNodeActions | undefined>(() => {
    if (!view) return undefined;
    return {
      isReadOnly,
      baseSeq: view.seq,
      draft: (nodeId, target, baseSeq) => act(draftAction({ ...view, seq: baseSeq ?? view.seq }, nodeId, target)),
    };
  }, [view, isReadOnly, act]);

  const onChange = useCallback(
    async (nodeId: string, value: HumanInputValue) => {
      if (!view) return;
      setFormStatus('saving');
      const result = await act({ action: 'change', node_id: nodeId, value, base_seq: view.seq });
      setFieldErrors((held) => withFieldError(held, nodeId, result));
      setFormStatus(result.status);
      return result.status === 'saved' ? result.seq : undefined;
    },
    [view, act],
  );

  const onSubmit = useCallback(
    async (nodeId: string, values: Record<string, HumanInputValue>) => {
      if (!view) return;
      let keys = buttonKeys.current.get(nodeId);
      if (!keys) {
        keys = new SendKeys();
        buttonKeys.current.set(nodeId, keys);
      }
      setFormStatus('saving');
      const result = await act(sendAction(view, nodeId, keys.next(), values));
      keys.settle(result);
      if (result.status === 'invalid') setFieldErrors(result.errors ?? {});
      else if (result.status === 'saved') setFieldErrors({});
      setFormStatus(result.status);
    },
    [view, act],
  );

  // A button or a selectable card reports to the owner. Only a refusal shows a
  // word: a press that the owner took changes the app, and that is its answer.
  const onActivate = useCallback(
    async (nodeId: string) => {
      const result = await act({ action: 'activate', node_id: nodeId });
      // An owner can refuse a press for the values typed so far, as Add refuses an empty task.
      if (result.status === 'invalid') setFieldErrors(result.errors ?? {});
      else if (result.status === 'saved') setFieldErrors((held) => (Object.keys(held).length === 0 ? held : {}));
      setFormStatus(result.status === 'saved' ? 'idle' : result.status);
      // A gallery card shows the app that its owner opens for the press.
      const key = result.status === 'saved' && view ? pressReveal(view, nodeId) : null;
      if (key && revealApp) revealApp({ extension: view?.extension, key });
    },
    [act, view, revealApp],
  );

  const onSelect = useCallback(
    (nodeId: string, itemIds: string[]) => {
      void act({ action: 'select', node_id: nodeId, item_ids: itemIds }).then((result) =>
        setFormStatus(result.status === 'saved' ? 'idle' : result.status),
      );
    },
    [act],
  );

  const onBoardAction = useCallback(
    async (action: Extract<ViewAction, { action: 'move' | 'edit' }>) => {
      const result = await act(action);
      setFormStatus(result.status === 'saved' ? 'idle' : result.status);
      return result.status === 'saved';
    },
    [act],
  );

  // One shortcut, pressed by its key or by its legend entry. A node shortcut
  // clicks the node itself, so a disabled or pending node ignores the key exactly
  // as it ignores a click. Owner actions wait in order: a game reads its moves in
  // the order they were pressed, and parallel requests can arrive out of order.
  const press = useCallback(
    (shortcut: LiveShortcut) => {
      setLit(shortcut.key);
      if (shortcut.node_id) {
        const target = surface.current?.querySelector<HTMLButtonElement>(
          `[data-node-id="${CSS.escape(shortcut.node_id)}"]`,
        );
        if (target && !target.disabled) target.click();
        return;
      }
      const queue = keyQueue.current;
      if (queue.waiting >= APP_KEY_QUEUE) return;
      queue.waiting += 1;
      queue.tail = queue.tail
        .then(() => act({ action: 'shortcut', key: shortcut.key }))
        .then((result) => setFormStatus(result.status === 'saved' ? 'idle' : result.status))
        .catch((error: unknown) => console.warn('app attachment: shortcut failed', viewId, shortcut.key, error))
        .finally(() => {
          queue.waiting -= 1;
        });
    },
    [act, viewId],
  );

  useEffect(() => {
    if (lit === null) return;
    const timer = setTimeout(() => setLit(null), KEY_FLASH_MS);
    return () => clearTimeout(timer);
  }, [lit]);

  // The opened app takes the focus, so its keys work at once, also when a row
  // behind it opened it. Closing gives the focus back to that row.
  // The dialog can mount its body again when its layer moves, so each new body
  // takes the focus that nothing else holds.
  const opener = useRef<Element | null>(null);
  const attachSurface = useCallback((node: HTMLDivElement | null) => {
    surface.current = node;
    if (!node) return;
    opener.current = opener.current ?? document.activeElement ?? document.body;
    const held = document.activeElement;
    if (!held || held === document.body || held === opener.current || !held.isConnected)
      node.focus({ preventScroll: true });
  }, []);
  useEffect(() => {
    return () => {
      const back = opener.current;
      if (back instanceof HTMLElement && back.isConnected) back.focus({ preventScroll: true });
    };
  }, []);

  useEffect(() => {
    if (shortcuts.length === 0) return;
    function onKey(event: KeyboardEvent) {
      if (event.defaultPrevented) return;
      // In a dialog, the key belongs to this app when nothing else holds the focus:
      // the page itself, the row that opened the app, or any control inside this
      // app's own dialog. A dialog opened over the app keeps its keys. In the
      // transcript, only a focus inside the app gives it the key, so the page keeps
      // its scroll keys and two open apps never share one press.
      const target = event.target;
      const frame = surface.current?.closest(isFramed ? '[data-app-frame]' : '[role="dialog"]') ?? null;
      if (isFramed ? !(target instanceof Node && frame?.contains(target)) : !isAppKeyTarget(target, frame, opener.current))
        return;
      // Enter and Space on a focused control press that control, as they always do.
      if (
        (event.key === 'Enter' || event.key === ' ') &&
        target instanceof Element &&
        target.closest('button, a[href], summary, [role="button"], [role="option"], [role="tab"]')
      )
        return;
      const shortcut = matchShortcut(shortcuts, event);
      if (!shortcut) return;
      event.preventDefault();
      press(shortcut);
    }
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [shortcuts, press, isFramed]);

  const log = view?.log;
  const appLog = useAppLog(log, surface, isFramed);

  const title = view?.title || fallbackTitle;
  const state = !view
    ? ''
    : isAway
      ? isConnectRefused
        ? 'Disconnected'
        : 'Connecting'
      : sid === null
        ? globalAppStateWord(view)
        : appStateWord(view);
  // The dot on the icon gives the state; the band names only an action result.
  const dotState = view ? state : undefined;
  const subtitle = view ? (
    <span className="flex min-w-0 items-center gap-2">
      {/* A read-only app says why in its dot; an old refusal adds nothing. */}
      <ActionStatus status={isReadOnly ? 'idle' : formStatus} isOnBand />
    </span>
  ) : undefined;
  const [bandSlot, setBandSlot] = useState<HTMLElement | null>(null);
  const legend = useMemo(() => (view ? legendShortcuts(shortcuts, view.nodes) : []), [shortcuts, view]);
  const footer =
    view && legend.length > 0 ? (
      <KeyLegend shortcuts={legend} nodes={view.nodes} lit={lit} onPress={press} />
    ) : undefined;
  const body = (
    <div
      ref={attachSurface}
      tabIndex={-1}
      className={`min-w-0 focus:outline-none ${isInline ? '' : 'min-h-0 flex-1 overflow-y-auto overscroll-contain'}`}
      data-app-surface={viewId}
      onScroll={rememberScroll}
      onKeyDown={(event) => {
        if (event.defaultPrevented || event.nativeEvent.isComposing || event.keyCode === 229 || event.altKey || event.shiftKey) return;
        if (event.key.toLowerCase() === 'f' && (event.metaKey || event.ctrlKey)) {
          const find = surface.current?.querySelector<HTMLButtonElement>('[data-diff-find]');
          if (find) {
            event.preventDefault();
            event.stopPropagation();
            find.click();
          }
        }
      }}
    >
      <BandSlotContext value={bandSlot}>
      <ReviewMemoryContext value={memoryKey}>
        <ReviewPrefsContext value={prefsKey}>
          {view ? (
            <LiveViewPanel
              view={view}
              inDialog
              isSettled={view.is_closed === true}
              app={actions}
              errors={fieldErrors}
              onActivate={isReadOnly ? undefined : onActivate}
              onSelect={isReadOnly ? undefined : onSelect}
              onBoardAction={isReadOnly ? undefined : onBoardAction}
              onChange={isReadOnly ? undefined : onChange}
              onSubmit={isReadOnly ? undefined : onSubmit}
              load={
                sid === null
                  ? undefined
                  : (nodeId, from, limit, query) => client.liveViewLog(sid, viewId, nodeId, from, limit, query)
              }
            />
          ) : (
            <Text as="p" variant="description" role="status" className="px-3 py-4 text-center">
              {isMissing ? 'Cannot read this app.' : 'Loading…'}
            </Text>
          )}
        </ReviewPrefsContext>
      </ReviewMemoryContext>
      </BandSlotContext>
    </div>
  );
  const leave = closeLabel ?? `Close app ${title}`;
  const wrapsHeader = Boolean(view?.header?.length);
  const bandActions = (
    <div className={wrapsHeader ? 'app-header-actions' : 'contents'}>
      <span ref={setBandSlot} className="contents" />
      <AppBandMenu
        log={log}
        title={title}
        isLogOpen={appLog.isOpen}
        onToggleLog={appLog.toggle}
        onFullScreen={onFullScreen}
      />
    </div>
  );
  const logPanel = appLog.isOpen && log ? <AppLogPanel log={log} title={title} isPane={!isFramed} /> : null;
  const backButton = backLabel ? (
    <BandButton label={backLabel} onClick={onClose}>
      <ChevronIcon back className="size-4" />
    </BandButton>
  ) : undefined;
  if (isFramed) {
    return (
      // Escape inside the app closes it, as it closes the dialog. An armed control
      // inside stops the key first.
      <section
        aria-label={title}
        data-app-frame={viewId}
        className={`app-header-container flex min-w-0 flex-col bg-panel ${isPane ? 'min-h-0 flex-1' : 'border border-edge-strong'}`}
        onKeyDown={(event) => {
          if (event.key === 'Escape' && !event.defaultPrevented) {
            event.preventDefault();
            onClose();
          }
        }}
      >
        {isPane ? (
          <PaneHeader
            title={title}
            subtitle={subtitle}
            leading={<>{backButton}<AppMark icon={view?.icon} state={dotState} className="mx-1 size-4 shrink-0" /></>}
            actions={bandActions}
            wrapActions={wrapsHeader}
            {...closeWith(backLabel ? undefined : onClose, leave)}
          />
        ) : (
          <DialogHeader
            title={title}
            isTitleTruncated={!wrapsHeader}
            subtitle={subtitle}
            leading={<>{backButton}<AppMark icon={view?.icon} state={dotState} className={BAND_ICON} /></>}
            actions={bandActions}
            wrapActions={wrapsHeader}
            {...closeWith(backLabel ? undefined : onClose, leave)}
          />
        )}
        {/* In a pane the log takes at most half of the frame and scrolls; the app keeps the rest. */}
        {logPanel && (
          <div className={`border-t border-edge-strong ${isPane ? 'flex max-h-[50%] min-h-0 flex-col' : ''}`}>{logPanel}</div>
        )}
        {/* A pane header is light like the app, so the app meets it without a rule, as in T3 Code. */}
        <div
          className={`${isPane && !logPanel ? '' : 'border-t border-edge-strong'} ${isPane ? 'flex min-h-0 flex-1 flex-col' : ''}`}
        >
          {body}
        </div>
        {footer && (
          <footer className="border-t border-edge-strong bg-panel-2 px-4 py-2 font-mono text-meta text-dialog-hint">
            {footer}
          </footer>
        )}
      </section>
    );
  }
  return (
    <RunDialog
      title={title}
      leading={<AppMark icon={view?.icon} state={dotState} className={BAND_ICON} />}
      subtitle={subtitle}
      footer={footer}
      closeLabel={closeLabel}
      within={sid === null ? 'app' : 'session'}
      actions={bandActions}
      wrapActions={wrapsHeader}
      onClose={onClose}
    >
      {logPanel}
      {body}
    </RunDialog>
  );
}

/**
 * An app in the transcript: one row that names it and opens it in its place.
 * The row reads nothing until it opens; the title comes from the app once it is read.
 * Full screen opens the same app in the session dialog. An app without the inline
 * surface never shows its frame in the turn: its row opens it full screen.
 */
export const AppAttachmentRow = memo(function AppAttachmentRow({
  client,
  sid,
  attachment,
  embedded = false,
}: {
  client: GatewayClient;
  sid: string;
  attachment: IterationAttachment;
  embedded?: boolean;
}) {
  const viewId = attachment.view_id ?? '';
  const name = appFallbackTitle(attachment.filename);
  const [opened, setOpened] = useVisitState(JSON.stringify([client.base, sid, viewId, 'opened']), false);
  const [isFull, setFull] = useVisitState(JSON.stringify([client.base, sid, viewId, 'full']), false);
  // The session list knows where the app shows. A row outside it learns it from its read.
  const known = useContext(SessionAppViewsContext).find((one) => one.id === viewId);
  const [readInline, setReadInline] = useState<boolean | null>(null);
  const inline = readInline ?? appSurfaces(known).inline;
  const place = useRef<HTMLDivElement | null>(null);
  const isOpenable = !known || canOpenApp(known);
  const word = known && !isOpenable ? appStateWord(known) : '';
  // A disconnected app does not open again when the transcript comes back. The first
  // list read of the session decides, because the held list can be old.
  const isAppsRead = useContext(SessionAppsReadContext);
  const [isRestoring, setRestoring] = useState(opened);
  const isRestoreRefused = isRestoring && !isOpenable;
  useEffect(() => {
    if (!isRestoring) return;
    if (isRestoreRefused) {
      setOpened(false);
      setFull(false);
      setRestoring(false);
    } else if (isAppsRead) setRestoring(false);
  }, [isRestoring, isRestoreRefused, isAppsRead, setOpened, setFull]);
  const frame = shownAppFrame(opened && !isRestoreRefused ? (isFull ? 'full' : 'inline') : 'row', inline);
  const go = useCallback(
    (step: 'open' | 'full' | 'escape' | 'close') => {
      if (step === 'open' && !isOpenable) return;
      const next = appFrameStep(frame, step, inline);
      setOpened(next !== 'row');
      setFull(next === 'full');
      // The app replaces its row, so a close gives the focus to the row that comes back.
      if (next === 'row')
        requestAnimationFrame(() => place.current?.querySelector<HTMLElement>('button')?.focus({ preventScroll: true }));
    },
    [frame, inline, isOpenable, setOpened, setFull],
  );
  const open = useCallback(() => go('open'), [go]);
  const onView = useCallback((view: LiveViewModel) => setReadInline(appSurfaces(view).inline), [setReadInline]);
  if (!viewId) return null;
  const row = embedded ? (
    <ExecutionAction onClick={open} disabled={!isOpenable} aria-label={`Open app ${name}`}>
      <AppIcon name={known?.icon} className="size-4 shrink-0" />
      <span className="min-w-0 flex-1 truncate">{name}</span>
      {word && <span className="shrink-0 text-meta text-footer-muted">{word}</span>}
    </ExecutionAction>
  ) : (
    <ListRow onClick={open} disabled={!isOpenable} title={name} aria-label={`Open app ${name}`} className={APP_ROW_FOCUS}>
      <AppIcon name={known?.icon} className="size-4 shrink-0 text-accent-ink" />
      <span className="min-w-0 flex-1 truncate font-mono text-ui text-muted">{name}</span>
      {word && <span className="shrink-0 font-mono text-meta text-footer-muted">{word}</span>}
    </ListRow>
  );
  return (
    <div ref={place} className="min-w-0">
      {frame === 'inline' ? (
        <AppSurface
          client={client}
          sid={sid}
          viewId={viewId}
          fallbackTitle={name}
          isInline
          onView={onView}
          onFullScreen={() => go('full')}
          onClose={() => go('close')}
        />
      ) : (
        row
      )}
      {frame === 'full' && (
        <AppSurface
          client={client}
          sid={sid}
          viewId={viewId}
          fallbackTitle={name}
          onView={onView}
          // Escape leaves full screen first: back to the turn, or to the row.
          closeLabel={inline ? `Leave full screen ${name}` : undefined}
          onClose={() => go('escape')}
        />
      )}
    </div>
  );
});

/** One app of the session list, with its title and state. An app that cannot connect cannot open. */
export function AppListRow({
  view,
  stateWord = appStateWord,
  onOpen,
}: {
  view: LiveViewModel;
  stateWord?: (view: LiveViewModel) => string;
  onOpen: (view: LiveViewModel) => void;
}) {
  const word = stateWord(view);
  const isOpenable = canOpenApp(view);
  return (
    <ListRow
      onClick={() => {
        if (isOpenable) onOpen(view);
      }}
      disabled={!isOpenable}
      title={view.title}
      aria-label={`Open app ${view.title}`}
      className={APP_ROW_FOCUS}
    >
      <AppIcon name={view.icon} className="size-4 shrink-0 text-accent-ink" />
      <span className="min-w-0 flex-1 truncate font-mono text-ui text-white">{view.title}</span>
      {word && <span className="shrink-0 font-mono text-meta text-footer-muted">{word}</span>}
    </ListRow>
  );
}

/** A list of apps in a dialog. A pick opens one app; Escape closes the list. */
export function AppsListDialog({
  title,
  empty,
  within,
  apps,
  stateWord,
  onPick,
  onClose,
}: {
  title: string;
  /** The note of an empty list. */
  empty: string;
  within: 'app' | 'session';
  apps: readonly LiveViewModel[];
  stateWord?: (view: LiveViewModel) => string;
  onPick: (view: LiveViewModel) => void;
  onClose: () => void;
}) {
  useEffect(() => {
    function onKey(event: KeyboardEvent) {
      if (event.key !== 'Escape' || event.defaultPrevented) return;
      event.preventDefault();
      onClose();
    }
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [onClose]);
  return (
    <Modal within={within} size="fit" onDismiss={onClose}>
      <DialogFrame title={title} closeLabel={`Close ${title.toLowerCase()}`} onClose={onClose}>
        {apps.length === 0 ? (
          <Text as="p" variant="description" role="status" className="px-3 py-4 text-center">
            {empty}
          </Text>
        ) : (
          <ul aria-label={title} className="min-w-0">
            {apps.map((view) => (
              <li key={view.id}>
                <AppListRow view={view} stateWord={stateWord} onOpen={onPick} />
              </li>
            ))}
          </ul>
        )}
      </DialogFrame>
    </Modal>
  );
}

/**
 * The apps of a session, newest last. Keep the last read while the list refreshes.
 *
 * The list follows the session stream: a new app joins it, a patch or a close
 * changes its row, and a missed patch or a reconnect reads the list again.
 */
export function useSessionApps(
  client: GatewayClient,
  sid: string,
  /** Hears the list after each read from the gateway. */
  onRead?: (apps: readonly LiveViewModel[]) => void,
): LiveViewModel[] {
  const hub = useContext(SessionEventsContext);
  const onReadRef = useRef(onRead);
  useEffect(() => {
    onReadRef.current = onRead;
  }, [onRead]);
  const [apps, setAppsState] = useVisitState<LiveViewModel[]>(
    client.base ? JSON.stringify([client.base, sid, 'acknowledged-apps']) : null,
    [],
  );
  const held = useRef<LiveViewModel[]>(apps);
  const [generation, setGeneration] = useState(0);
  const setApps = useCallback((next: LiveViewModel[]) => {
    if (next.length === held.current.length && next.every((view, at) => view === held.current[at])) return;
    held.current = next;
    setAppsState(next);
  }, [setAppsState]);
  useEffect(() => {
    const controller = new AbortController();
    client
      .appViews(sid, false, controller.signal)
      .then((views) => {
        if (controller.signal.aborted) return;
        // A slow list never undoes a patch that arrived while it was read.
        const now = held.current;
        setApps(views.map((read) => newerAppView(now.find((one) => one.id === read.id) ?? null, read)));
        onReadRef.current?.(held.current);
      })
      .catch((error: unknown) => {
        if (!controller.signal.aborted) console.warn('app attachments: list failed', sid, error);
      });
    return () => controller.abort();
  }, [client, sid, generation, setApps]);

  useEffect(
    () =>
      onSettingChange(client.base, (updated) => {
        if (isAppSurfaceSetting(updated.id)) setGeneration((one) => one + 1);
      }),
    [client],
  );

  useEffect(() => {
    if (!hub) return;
    const reread = () => setGeneration((one) => one + 1);
    const offEvents = hub.subscribeSession(
      sid,
      (event) => {
        const now = held.current;
        if (event.type === VIEW_OPEN_EVENT) {
          const read = liveViewFromWire(event.view);
          if (!read || read.placement !== 'attachment') return;
          // The list keeps only the entry of an app. The opened app reads its own body.
          const opened = appSummary(read);
          const at = now.findIndex((one) => one.id === opened.id);
          if (at < 0) {
            setApps([...now, opened]);
            return;
          }
          const next = now.slice();
          next[at] = newerAppView(now[at], opened);
          setApps(next);
          return;
        }
        if (event.type !== VIEW_PATCH_EVENT && event.type !== VIEW_CLOSE_EVENT) return;
        let isReread = false;
        let changed = false;
        const next = now.map((app) => {
          const folded = foldAppEvent(app, event);
          if (folded.isReread) isReread = true;
          if (folded.view !== app) changed = true;
          return folded.view;
        });
        if (changed) setApps(next);
        if (isReread) reread();
      },
      { replay: false },
    );
    let wasConnected: boolean | null = null;
    const offConnection = hub.subscribeConnection((connected) => {
      if (connected && wasConnected === false) reread();
      wasConnected = connected;
    });
    return () => {
      offEvents();
      offConnection();
    };
  }, [hub, sid, setApps]);
  return apps;
}
