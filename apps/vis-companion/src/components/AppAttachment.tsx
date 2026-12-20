/**
 * An app attachment: a card in the transcript and the full app surface that it
 * opens in its place. The surface reads the app from the gateway, folds the session events of
 * its view and saves through `draft`, `change` and `submit` actions.
 */

import { createContext, memo, useCallback, useContext, useEffect, useEffectEvent, useMemo, useRef, useState } from 'react';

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
import { appFrameStep, appSurfaces, isAppSurfaceSetting, pressReveal, shownAppFrame, type AppFrame, type AppReveal } from '../lib/app-surfaces';
import { foldGlobalAppView, globalAppStateWord } from '../lib/global-apps';
import type { HumanInputValue } from '../lib/human-input';
import { nestedLiveNodes, type LiveShortcut, type LiveView as LiveViewModel, type LiveNode } from '../lib/live-view';
import {
  ariaShortcut,
  isAppKeyTarget,
  legendShortcuts,
  matchShortcut,
  shortcutLabel,
  shortcutName,
} from '../lib/app-shortcuts';
import { SessionEventsContext } from '../lib/session-events';
import { retryColdRead, type SessionSubscriptionHub } from '../lib/subscriptions';
import type { IterationAttachment, SseEvent } from '../lib/types';
import { VIEW_PATCH_EVENT, type ViewAction, type ViewCopy, type ViewReorderAction } from '../lib/view';
import type { AppNodeActions } from './AppNodes';
import { ActionStatus } from './ReviewDraft';
import { ReviewMemoryContext, ReviewPrefsContext, useReviewScroll, useVisitState } from '../lib/review-memory';
import { LiveViewPanel, RunDialog } from './LiveView';
import { AppBandMenu, AppLogPanel } from './AppLog';
import { AppIcon, ChevronIcon } from './icons';
import { BandSlotContext } from '@/components/ui/band-slot';
import { DialogContent, DialogHeader, Dialog, DialogPaneHeader } from '@/components/ui/dialog';
import { Item } from '@/components/ui/item';
import { Button } from '@/components/ui/button';
import { Kbd } from '@/components/ui/kbd';
import { closeWith } from '@/components/ui/layers';
import { Text } from '@/components/ui/text';

// A shortcut has a 44px touch target and a 20px pointer face.
const SHORTCUT_CLASS =
  'inline-flex h-11 min-h-11 min-w-11 shrink-0 items-center justify-center gap-(--layout-compact) whitespace-nowrap px-(--layout-compact) face-app type-caption emphasis-strong casing-original spacing-default text-dialog-hint hover:text-white data-[lit]:text-accent-ink data-[lit]:hover:text-accent-ink transition-colors duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none mouse:-mx-(--layout-xs) mouse:h-5 mouse:min-h-5 mouse:min-w-0 mouse:px-(--layout-xs)';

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
        if (event.view_id === viewId) rereadAfterEvent(false);
        return;
      }
      const folded = sid === null ? foldGlobalAppView(held, event) : foldAppEvent(held, event);
      if (folded.view !== held) commit(folded.view);
      if (folded.isReread) rereadAfterEvent(event.type === VIEW_PATCH_EVENT);
    };
    return sid === null ? hub.subscribeFleet(fold) : hub.subscribeSession(sid, fold);
  }, [hub, sid, viewId, commit, read, rereadAfterEvent]);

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
      className="-mx-(--layout-lg) -my-(--layout-sm) flex flex-nowrap gap-x-(--layout-xs) overflow-x-auto px-(--layout-md) [scrollbar-width:none] sm:flex-wrap sm:overflow-x-visible mouse:gap-x-(--layout-md) mouse:gap-y-(--layout-gap) mouse:px-(--layout-lg) mouse:py-(--layout-sm)"
    >
      {shortcuts.map((shortcut) => {
        const label = shortcutLabel(shortcut, shortcut.node_id ? nodeLabel(nodes, shortcut.node_id) : undefined);
        return (
          <Button
            key={shortcut.key}
            type="button"
            // The cap is decorative, so the name says the key: `Next, key n`.
            aria-label={shortcutName(shortcut, label)}
            aria-keyshortcuts={ariaShortcut(shortcut.key)}
            data-shortcut-key={shortcut.key}
            variant="plain"
            nativeClick
            className={SHORTCUT_CLASS}
            data-lit={lit === shortcut.key ? '' : undefined}
            onClick={() => onPress(shortcut)}
          >
            <Kbd keyName={shortcut.key} lit={lit === shortcut.key} />
            <span>{label}</span>
          </Button>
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
const BAND_ICON = 'ml-(--layout-gutter) size-4 shrink-0 self-center';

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
          className={`absolute -bottom-0.5 -right-0.5 size-[7px] ring-2 ring-panel ${state ? 'bg-err-ink' : 'bg-ok-ink'}`}
        />
      )}
    </span>
  );
}

function useAppActions(view: AppViewState['view'], act: AppViewState['act']) {
  const revealApp = useContext(AppRevealContext);
  const buttonKeys = useRef(new Map<string, SendKeys>());
  const [formStatus, setFormStatus] = useState<AppActionStatus>('idle');
  const [fieldErrors, setFieldErrors] = useState<Readonly<Record<string, string>>>({});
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
    async (nodeId: string, copy?: ViewCopy) => {
      const result = await act({ action: 'activate', node_id: nodeId, ...(copy ? { copy } : {}) });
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

  const onReorder = useCallback(
    (action: ViewReorderAction) => {
      void act(action).then((result) => setFormStatus(result.status === 'saved' ? 'idle' : result.status));
    },
    [act],
  );

  return {
    formStatus, setFormStatus, fieldErrors, isReadOnly, shortcuts,
    actions, onChange, onSubmit, onActivate, onSelect, onReorder,
  };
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
  const { view, isMissing, act, isAway, isConnectRefused } = useAppView(client, sid, viewId, hub, onView);
  const isFramed = isInline || isPane;
  const {
    formStatus, setFormStatus, fieldErrors, isReadOnly, shortcuts,
    actions, onChange, onSubmit, onActivate, onSelect, onReorder,
  } = useAppActions(view, act);
  const [lit, setLit] = useState<string | null>(null);
  const surface = useRef<HTMLDivElement | null>(null);
  const memoryKey = JSON.stringify([client.base, sid, viewId]);
  // A view id is new at each open; the app key names the same app again.
  const prefsKey = view?.key ? JSON.stringify([client.base, sid, view.key]) : null;
  const rememberScroll = useReviewScroll(memoryKey, surface, view !== null);
  const keyQueue = useRef<{ tail: Promise<unknown>; waiting: number }>({ tail: Promise.resolve(), waiting: 0 });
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
    [act, viewId, setFormStatus],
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

  const pressShortcut = useEffectEvent(press);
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
      pressShortcut(shortcut);
    }
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [shortcuts, isFramed]);

  const log = view?.log;
  const appLog = useAppLog(log, surface, isFramed);

  const { title, dotState, subtitle } = appHeading({ view, fallbackTitle, isAway, isConnectRefused, sid, isReadOnly, formStatus });
  const [bandSlot, setBandSlot] = useState<HTMLElement | null>(null);
  const legend = useMemo(() => (view ? legendShortcuts(shortcuts, view.nodes) : []), [shortcuts, view]);
  const footer =
    view && legend.length > 0 ? (
      <KeyLegend shortcuts={legend} nodes={view.nodes} lit={lit} onPress={press} />
    ) : undefined;
  const body = (
    <AppBody {...{
      attachSurface, isInline, viewId, rememberScroll, surface, bandSlot, memoryKey, prefsKey, view,
      actions, fieldErrors, isReadOnly, onActivate, onSelect, onReorder, onChange, onSubmit, sid, client,
      isMissing,
    }} />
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
    <Button variant="band" size="icon" title={backLabel} aria-label={backLabel} onClick={onClose}>
      <ChevronIcon back className="size-4" />
    </Button>
  ) : undefined;
  if (isFramed) {
    return (
      // Escape inside the app closes it, as it closes the dialog. An armed control
      // inside stops the key first.
      <FramedApp {...{
        title, viewId, isPane, onClose, subtitle, backButton, view, dotState, bandActions, wrapsHeader,
        backLabel, leave, logPanel, body, footer,
      }} />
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

function AppRowButton({ embedded, name, word, open, isOpenable, icon }: {
  embedded: boolean;
  name: string;
  word: string;
  open: () => void;
  isOpenable: boolean;
  icon?: LiveViewModel['icon'];
}) {
  return embedded ? (
    <Button variant="execution" onClick={open} disabled={!isOpenable} aria-label={`Open app ${name}`}>
      <AppIcon name={icon} className="size-4 shrink-0" />
      <span className="min-w-0 flex-1 truncate">{name}</span>
      {word && <span className="shrink-0 type-caption text-footer-muted">{word}</span>}
    </Button>
  ) : (
    <Item onClick={open} disabled={!isOpenable} title={name} aria-label={`Open app ${name}`} className={APP_ROW_FOCUS}>
      <AppIcon name={icon} className="size-4 shrink-0 text-accent-ink" />
      <span className="min-w-0 flex-1 truncate face-app type-detail text-muted">{name}</span>
      {word && <span className="shrink-0 face-app type-caption text-footer-muted">{word}</span>}
    </Item>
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
  const [savedFrame, rememberFrame] = useVisitState<AppFrame>(JSON.stringify([client.base, sid, viewId, 'frame']), 'row');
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
  const [restored, setRestored] = useState(savedFrame === 'row');
  const refused = !restored && !isOpenable;
  if (!restored && isAppsRead && !refused) setRestored(true);
  useEffect(() => {
    if (refused) rememberFrame('row');
  }, [refused, rememberFrame]);
  const frame = shownAppFrame(refused ? 'row' : savedFrame, inline);
  const go = useCallback(
    (step: 'open' | 'full' | 'escape' | 'close') => {
      if (step === 'open' && !isOpenable) return;
      const next = appFrameStep(frame, step, inline);
      setRestored(true);
      rememberFrame(next);
      // The app replaces its row, so a close gives the focus to the row that comes back.
      if (next === 'row')
        requestAnimationFrame(() => place.current?.querySelector<HTMLElement>('button')?.focus({ preventScroll: true }));
    },
    [frame, inline, isOpenable, rememberFrame],
  );
  const open = useCallback(() => go('open'), [go]);
  const onView = useCallback((view: LiveViewModel) => setReadInline(appSurfaces(view).inline), [setReadInline]);
  if (!viewId) return null;
  const row = <AppRowButton {...{ embedded, name, word, open, isOpenable }} icon={known?.icon} />;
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
    <Item
      onClick={() => {
        if (isOpenable) onOpen(view);
      }}
      disabled={!isOpenable}
      title={view.title}
      aria-label={`Open app ${view.title}`}
      className={APP_ROW_FOCUS}
    >
      <AppIcon name={view.icon} className="size-4 shrink-0 text-accent-ink" />
      <span className="min-w-0 flex-1 truncate face-app type-detail text-white">{view.title}</span>
      {word && <span className="shrink-0 face-app type-caption text-footer-muted">{word}</span>}
    </Item>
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
    <Dialog within={within} variant="fit" onOpenChange={onClose}>
      <DialogContent title={title} closeLabel={`Close ${title.toLowerCase()}`} onClose={onClose}>
        {apps.length === 0 ? (
          <Text as="p" variant="description" role="status" className="px-(--layout-md) py-(--layout-lg) text-center">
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
      </DialogContent>
    </Dialog>
  );
}

function appHeading({ view, fallbackTitle, isAway, isConnectRefused, sid, isReadOnly, formStatus }: {
  view: LiveViewModel | null;
  fallbackTitle: string;
  isAway: boolean;
  isConnectRefused: boolean;
  sid: string | null;
  isReadOnly: boolean;
  formStatus: "idle" | "saving" | "saved" | "offline" | "conflict" | "stale" | "closed" | "invalid" | "unbound" | "disconnected" | "failed";
}) {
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
    <span className="flex min-w-0 items-center gap-(--layout-gap)">
      {/* A read-only app says why in its dot; an old refusal adds nothing. */}
      <ActionStatus status={isReadOnly ? 'idle' : formStatus} isOnBand />
    </span>
  ) : undefined;
  return { title, dotState, subtitle };
}

function AppBody({
  attachSurface, isInline, viewId, rememberScroll, surface, bandSlot, memoryKey, prefsKey, view,
  actions, fieldErrors, isReadOnly, onActivate, onSelect, onReorder, onChange, onSubmit, sid, client,
  isMissing,
}: {
  attachSurface: (node: HTMLDivElement | null) => void;
  isInline: boolean;
  viewId: string;
  rememberScroll: () => void;
  surface: React.RefObject<HTMLDivElement | null>;
  bandSlot: HTMLElement | null;
  memoryKey: string;
  prefsKey: string | null;
  view: LiveViewModel | null;
  actions: AppNodeActions | undefined;
  fieldErrors: Readonly<Record<string, string>>;
  isReadOnly: boolean;
  onActivate: (nodeId: string, copy?: ViewCopy) => Promise<void>;
  onSelect: (nodeId: string, itemIds: string[]) => void;
  onReorder: (action: ViewReorderAction) => void;
  onChange: (nodeId: string, value: HumanInputValue) => Promise<number | undefined>;
  onSubmit: (nodeId: string, values: Record<string, HumanInputValue>) => Promise<void>;
  sid: string | null;
  client: GatewayClient;
  isMissing: boolean;
}) {
  return (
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
              {...(isReadOnly ? {} : { onActivate, onSelect, onReorder, onChange, onSubmit })}
              load={
                sid === null
                  ? undefined
                  : (nodeId, from, limit, query) => client.liveViewLog(sid, viewId, nodeId, from, limit, query)
              }
            />
          ) : (
            <Text as="p" variant="description" role="status" className="px-(--layout-md) py-(--layout-lg) text-center">
              {isMissing ? 'Cannot read this app.' : 'Loading…'}
            </Text>
          )}
        </ReviewPrefsContext>
      </ReviewMemoryContext>
      </BandSlotContext>
    </div>
  );
}

function FramedApp({
  title, viewId, isPane, onClose, subtitle, backButton, view, dotState, bandActions, wrapsHeader,
  backLabel, leave, logPanel, body, footer,
}: {
  title: string;
  viewId: string;
  isPane: boolean;
  onClose: () => void;
  subtitle: React.JSX.Element | undefined;
  backButton: React.JSX.Element | undefined;
  view: LiveViewModel | null;
  dotState: string | undefined;
  bandActions: React.JSX.Element;
  wrapsHeader: boolean;
  backLabel: string | undefined;
  leave: string;
  logPanel: React.JSX.Element | null;
  body: React.JSX.Element;
  footer: React.JSX.Element | undefined;
}) {
  return (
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
        <DialogPaneHeader
          title={title}
          subtitle={subtitle}
          leading={<>{backButton}<AppMark icon={view?.icon} state={dotState} className="mx-(--layout-xs) size-4 shrink-0" /></>}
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
      {/* A pane header is light like the app, so the app meets it without a rule. */}
      <div
        className={`${isPane && !logPanel ? '' : 'border-t border-edge-strong'} ${isPane ? 'flex min-h-0 flex-1 flex-col' : ''}`}
      >
        {body}
      </div>
      {footer && (
        <footer className="border-t border-edge-strong bg-panel-2 px-(--layout-lg) py-(--layout-sm) face-app type-caption text-dialog-hint">
          {footer}
        </footer>
      )}
    </section>
  );
}
