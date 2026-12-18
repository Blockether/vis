import {
  type ComponentProps,
  memo,
  type ReactNode,
  useCallback,
  useDeferredValue,
  useEffect,
  useEffectEvent,
  useMemo,
  useRef,
  useState,
} from 'react';
import type { GatewayConn, SettingsTarget } from './lib/types';
import { nextOpenTarget, type OpenTarget } from './lib/open-session';
import { OpenMachineSettings, OpenScopedSettings } from './lib/open-settings';
import { useFindKey } from './lib/find-key';
import { type Compat, compatFromHealth, shouldRereadCompat } from './lib/compat';
import {
  GatewayClient,
  type TranscriptSearchTarget,
  normalizeBase,
  onGatewayIncompatible,
  onSettingChange,
  onSettingsChanged,
} from './lib/gateway';
import {
  forgetOpenSession,
  getPrimaryConnection,
  loadConnections,
  loadConnectionsSync,
  saveMachineOrder,
  loadOpenSession,
  rememberOpenSession,
  setActiveUrl,
  setPrimaryUrl,
  switchConnectionUrl,
  updateConnection,
  upsertConnection,
  removeConnection,
} from './lib/storage';
import type { OpenSession } from './lib/storage';
import {
  bestAddress,
  hostOf,
  isUpgrade,
  mergeAddresses,
  normalizeAddress,
  reachOf,
} from './lib/endpoints';
import { desktopInvoke } from './lib/desktop';
import { usePrivateLinks } from './hooks/usePrivateLinks';
import {
  LOCAL_GATEWAY_URL,
  bootLocalEngine,
  clearLocalPairing,
  isLocalPaired,
  useLocalEngine,
} from './lib/local-engine';
import { isIosNativeApp } from './lib/host';
import { machineOutage } from './lib/fleet-outage';
import { onAway, onWake, onWakeThrottled } from './lib/wake';
import {
  forgetUnreachableAddresses,
  isProbeDue,
  noteReachable,
  noteUnreachable,
} from './lib/reachability';
import { splitScreen } from './lib/split-screen';
import { SessionEventsContext } from './lib/session-events';
import { SessionSubscriptionHub } from './lib/subscriptions';
import { parsePairing } from './lib/pairing';
import { onPairingLink } from './lib/deeplink';
import {
  hydratePendingShare,
  parseShareLink,
  onSharedText,
  receiveSharedText,
  peekUnclaimedShare,
  claimPendingShare,
  dropPendingShare,
  type SharedPayload,
} from './lib/share-intake';
import { discardSharedFiles } from './lib/share-files';
import { connectWebLaunch, type WebLaunch } from './lib/web-launch';
import { paintThemePref } from './lib/theme';
import { getThemePref } from './lib/storage';
import { Button, SidebarToggle } from '@/components/ui/button';
import { BrandLogo } from './components/BrandLogo';
import { useBrand, VIS_NAME } from './lib/brand';
import { appIconName } from './lib/view';
import { CommandSurface } from './components/CommandSurface';
import { CommandProvider, CommandRegistry, CommandScope, useCommands, type CommandHandlers } from './lib/commands';
import { SessionActive } from './lib/session-active';
import { UsageBar } from './components/UsageBar';
import {
  AlertIcon,
  AppIcon,
  ChevronIcon,
  KeyArrowIcon,
  LoadingIcon,
  NewSessionIcon,
  SearchIcon,
  SettingsIcon,
  SidebarIcon,
} from './components/icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem } from '@/components/ui/dropdown-menu';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';
import { menuPosition, type MenuPosition } from './lib/anchored-menu';
import { identityPatch, projectPath } from './lib/fleet';
import { randomUuid } from './lib/uuid';
import { GlobalApps } from './components/GlobalApps';
import { LiveVoiceDock } from './components/LiveVoiceDock';
import { isLiveVoiceActive, isLiveVoiceOf, useLiveVoice } from './lib/live-voice-owner';
import { listedGlobalApps, useGlobalApps } from './lib/global-apps';
import { canOpenApp } from './lib/app-view';
import type { LiveView } from './lib/live-view';
import { ConnectScreen } from './screens/ConnectScreen';
import { SessionsScreen } from './screens/SessionsScreen';
import { IncompatibleScreen } from './screens/IncompatibleScreen';
import {
  isSessionEntered,
  parseRoute,
  parseSessionDeepLink,
  screenKey,
  sessionHash,
  tabHash,
} from './lib/router';
import { requestMcpAppOpen } from './lib/mcp-app';
import { parseTalkLink, talkConnection, type TalkLink } from './lib/talk';
import { reclaimViewportForExternalNavigation, useVisualViewportShell } from './lib/viewport';
import { dismissTopLayer } from './lib/edge-back';
import { App as CapacitorApp } from '@capacitor/app';
import {
  acquirePushToken,
  cachedPushToken,
  deviceRegistration,
  ensureAndroidChannel,
  isPushSupported,
  maskToken,
  onPushTap,
  pushPermission,
  pushPlatform,
} from './lib/push';
import { drainPushRevocations, syncFleetPush } from './lib/notify';
import {
  drainWebPushRevocations,
  isWebNotificationsPlatform,
  registerWebServiceWorker,
  syncWebPushRegistrations,
} from './lib/web-push';
import {
  isGrantFresh,
  registerForPush,
  registeredIds,
  relayUrlFor,
  unregisterFromPush,
} from './lib/relay';
import { isShellChromeVisible, isShellSplit, shellScreen, type ShellScreen } from './lib/shell';
import { useDeskRail } from './lib/fit-rows';
import {
  sidebarRailClass,
  useSidebar,
} from './lib/sidebar';
import { EmptyPane } from './screens/EmptyPane';
import { ScopedSettingsScreen, warmScopedSettings } from './screens/settings/ScopedSettingsScreen';
import { pushIntentFrom, resolvePushIntent, type PushIntent } from './lib/push-intent';

type Tab = 'sessions' | 'connect';

/** How long a parked share still steers navigation on the next launch. */
const RESUMABLE_SHARE_MS = 5 * 60 * 1000;

/**
 * How long after a transcript was last on screen a cold start still reopens it.
 * The pointer is re-stamped as the app goes to the background, so this measures
 * absence, not reading time: a relaunch minutes after iOS discarded the
 * WebContent process lands back in the conversation; one hours later lands on
 * the list, where a stale transcript would only mislead.
 */
const RESUMABLE_SESSION_MS = 15 * 60 * 1000;

/** The saved gateway a cold start may reopen `open` on, or null to start on the list. */
function resumableConnection(
  open: OpenSession,
  conns: GatewayConn[],
  now = Date.now(),
): GatewayConn | null {
  if (now - open.at > RESUMABLE_SESSION_MS) return null;
  // A machine the fleet already knows to be dark gets the list with its
  // "not answering" tile, never a transcript that cannot be read or written.
  if (machineOutage(open.url) !== null) return null;
  return conns.find((c) => c.url === open.url) ?? null;
}

// The splash is allowed to be a moment, never a state. Reading the stored
// gateways is a native bridge call, and an iOS bridge can go silent after the
// OS recycled the webview in the background (`lib/bridge.ts`), so the reveal is
// also on a timer: painting a connection-less shell beats painting nothing
// until the user force-quits.
const BOOT_REVEAL_MS = 3_000;

// Losing the gateway must cost a bounded amount of work. Every recovery sweep
// re-reads capabilities and pings each known address, and each failed ping
// reports "unreachable" again: unthrottled, that feeds itself. Measured on the
// simulator against a dead gateway it produced ~300 fetches per second, which
// pinned the WebKit process and left the session list stuck on its skeleton
// forever. Sweep on the leading edge, then at most once per window.
const RECOVERY_SWEEP_MIN_GAP_MS = 5_000;

// Wake CHORES: sweeps whose answer cannot change between two glances at the
// phone. Every resume used to re-enter both of them in full, so a minute of
// ordinary use re-asked every paired machine everything it had just answered —
// and the live streams reopened behind that traffic. A real loss of the gateway
// still goes through `recoveryNonce` above, which is not throttled here.
const RECOVERY_WAKE_MIN_GAP_MS = 30_000;
const BOOT_HEALTH_MAX_AGE_MS = 500;
const PUSH_SWEEP_WAKE_MIN_GAP_MS = 60_000;

// The launch screen is the session LIST, but the transcript renderer behind it —
// `SessionScreen` with `ChatContent`, react-markdown/remark and Prism plus a
// dozen grammars — sat in the SAME chunk, so every cold start parsed and ran all
// 857 kB before painting a row. Split both heavy screens out and warm them the
// moment the list is up: by the time anything is tapped the module is resolved,
// and `splitScreen` mounts it in the same commit, with no fallback.
//
// Each split screen keeps its own boundary so a miss costs that screen, never the
// app shell. The transcript's fallback is the same ink sheet its own veil paints,
// so a cold open reads as the load it already was; a dialog just arrives a frame
// later.
const sessionScreen = splitScreen(
  async () => (await import('./screens/SessionScreen')).SessionScreen,
  <div className="h-full bg-ink" />,
);
const SessionScreen = sessionScreen.Screen;
const settingsDialog = splitScreen(
  async () => (await import('./screens/SettingsScreen')).SettingsDialog,
  null,
);
const SettingsDialog = settingsDialog.Screen;

function prefetchScreens() {
  sessionScreen.warm();
  settingsDialog.warm();
  warmScopedSettings();
}

/**
 * THE PHONE'S LIST IS ONE LAYER, AND THE SESSION PANE COVERS ALL OF IT. The machine
 * strip, the pinned project headers and the set bands carry their own `z-index`, and
 * the pane over the list carries none, so each of them painted over an open session.
 * Reported on a phone: the list's headers stood in the middle of the transcript.
 * `isolate` keeps them inside the list, under the pane that follows it. The class is
 * the same with and without a session on top, so neither way changes the list.
 */
const PHONE_LIST_CLASS = 'isolate h-full';

/**
 * THE PHONE'S LIST WHILE ANOTHER SCREEN FILLS THE SHELL. `display: none` would
 * discard the list's styles, layout and scroll offset, and the way back would
 * rebuild them for every row before its first frame.
 *
 * Under a session the list does not change at all: it keeps its place and its
 * drawing, and the transcript's opaque pane lies over the shell's whole frame above
 * it. Leaving uncovers the list as it was. Moving the list out from under the pane
 * instead made Chromium rebuild every row's compositor layers on the way back, and
 * hiding it any other way costs a pass over every row in WebKit, each way:
 * `content-visibility` drops and rebuilds its rendering, and the inherited
 * `visibility` and `inert` restyle it. `aria-hidden` keeps it from screen readers.
 *
 * The connect and incompatible screens have no background of their own, so behind
 * them the list's contents are skipped instead. An engine without
 * `content-visibility` hides it.
 */
const PARKED_LIST_CLASS =
  'absolute inset-0 -z-10 [content-visibility:hidden] not-supports-[content-visibility:hidden]:invisible';

interface SessionListState {
  screen: ShellScreen;
  isVisible: boolean;
  canSplit: boolean;
  isSplit: boolean;
}

interface SessionListBox {
  className: string;
}

/** The box of the session list: the desk's rail, the phone's page, or parked out of view. */
function sessionListBox({ screen, isVisible, canSplit, isSplit }: SessionListState): SessionListBox {
  if (isVisible && isSplit) return { className: sidebarRailClass(true) };
  if (isVisible) return { className: PHONE_LIST_CLASS };
  if (canSplit) return { className: sidebarRailClass(false) };
  return { className: screen === 'session' ? PHONE_LIST_CLASS : PARKED_LIST_CLASS };
}
const PHONE_PANE_CLASS = 'isolate absolute inset-0 bg-ink';
const DESK_PANE_CLASS = 'h-full min-h-0 min-w-0 flex-1 bg-ink';

const MemoSessionsScreen = memo(SessionsScreen);

/**
 * THE LIST'S OWN UPDATE WAITS FOR THE FRAME THAT SHOWS IT. Leaving a session flips
 * `isVisible` and `openSession`, and the list re-renders every row on them. In the
 * task that uncovers the list, that pass held back its first frame. The rows on screen are
 * already right, so both props follow as a background render that yields to input,
 * and every other render of the shell skips the list while its props stand still.
 */
function SessionsList(props: ComponentProps<typeof SessionsScreen>) {
  const isVisible = useDeferredValue(props.isVisible);
  const openSession = useDeferredValue(props.openSession);
  return <MemoSessionsScreen {...props} isVisible={isVisible} openSession={openSession} />;
}

/** The pane of session `sid` on `conn`: one key for each session screen. */
const paneKey = (conn: GatewayConn, sid: string) => `${conn.url}:${sid}`;

/** A screen in the background has no way back of its own. */
const ignoreBack = () => {};

interface SessionPaneProps {
  className: string;
  /** Closing now uncovers the phone's list: hold the pane for that list's first frame. */
  isHeld: boolean;
  /** The pane stands under the open one: it keeps its state but takes no input. */
  isBackground?: boolean;
  /** The open session's screen; nothing once no session is open. */
  children: ReactNode;
}

/**
 * THE TRANSCRIPT YOU LEAVE GOES AFTER THE LIST IS BACK ON THE GLASS. Unmounting it
 * tears down thousands of nodes with their effects and subscriptions, and in the
 * task that uncovered the list that work held back the list's first frame. So on a
 * phone, leaving for the list keeps the pane one painted frame longer: moved off to
 * the right, hidden from screen readers, and showing
 * the element it last rendered, so nothing in it renders again. The frame after the
 * list is on screen takes it down. Anything else that closes the pane closes it at
 * once.
 */
function SessionPane({ className, isHeld, isBackground = false, children }: SessionPaneProps) {
  // The screen it last showed, kept the way React keeps a previous prop: the render
  // that closes the pane is the one that still needs it.
  const [held, setHeld] = useState<ReactNode>(null);
  if (children && held !== children) setHeld(children);
  if (!children && held && !isHeld) setHeld(null);
  const isClosing = !children && !!held;
  useEffect(() => {
    if (!isClosing) return;
    let timer = 0;
    const frame = requestAnimationFrame(() => {
      timer = window.setTimeout(() => setHeld(null));
    });
    return () => {
      cancelAnimationFrame(frame);
      window.clearTimeout(timer);
    };
  }, [isClosing]);
  const shown = children || held;
  if (!shown) return null;
  return (
    <div
      className={isClosing ? `${className} translate-x-full` : className}
      aria-hidden={isClosing || isBackground || undefined}
      inert={isBackground || undefined}
    >
      {shown}
    </div>
  );
}

interface AppProps {
  launch?: WebLaunch | null;
}

export function App({ launch = null }: AppProps = {}) {
  // Warm the split screens once the shell is up — off the critical path, so the
  // launch frame stays the list and the first tap still opens instantly.
  useEffect(() => {
    if (typeof window.requestIdleCallback === 'function') {
      const handle = window.requestIdleCallback(prefetchScreens, {
        timeout: 2_000,
      });
      return () => window.cancelIdleCallback(handle);
    }
    const timer = window.setTimeout(prefetchScreens, 300);
    return () => window.clearTimeout(timer);
  }, []);

  // localStorage mirrors the native connection store, so seed the first frame without
  // waiting for Capacitor Preferences to resolve asynchronously.
  const [conns, setConns] = useState<GatewayConn[]>(loadConnectionsSync);
  const [active, setActive] = useState<GatewayConn | null>(null);
  const [primary, setPrimary] = useState<GatewayConn | null>(null);
  const [tab, setTab] = useState<Tab>('sessions');
  // Why a `vis-agent web` launch did not connect this browser, shown on Machines.
  const [launchNotice, setLaunchNotice] = useState<string | null>(null);
  // The share still owed a session. The SHELL holds it because the list is the
  // chooser: until a composer takes it, every screen that could receive it has
  // to be able to say what is waiting.
  const [pendingShare, setPendingShare] = useState<SharedPayload | null>(peekUnclaimedShare);
  // The search question is fleet-wide, so the SHELL owns it: the bar opens the search
  // dialog, and the list answers in it (`SessionSearchDialog`).
  const [query, setQuery] = useState('');
  // The search DIALOG is open. It is shell state rather than the list's own because the
  // bar opens it, and every way into a session closes it with the query it reads.
  const [searching, setSearching] = useState(false);
  // Leaving the search clears its query, so the next search starts empty.
  const closeSearch = useCallback(() => {
    setSearching(false);
    setQuery('');
  }, []);
  const [searchLanding, setSearchLanding] = useState<{ pane: string; hit: TranscriptSearchTarget }>();
  const [openTarget, setOpenTarget] = useState<OpenTarget | null>(null);
  const [isSidebarShown, toggleSidebar, revealChooser] = useSidebar(
    openTarget ? paneKey(openTarget.conn, openTarget.sid) : undefined,
  );
  // A Talk link waits here until the launch route is applied.
  const [talkIntent, setTalkIntent] = useState<TalkLink | null>(null);
  const [settingsDestination, setSettingsDestination] = useState<{
    providerMachineUrl?: string;
    /** The provider row that machine settings focus, from a Sign in button (#406). */
    providerId?: string;
    machineUrl?: string;
  } | null>(null);
  // Settings of one project, group or session that another settings dialog opened (#373).
  const [scopedSettings, setScopedSettings] = useState<{
    client: GatewayClient;
    target: SettingsTarget;
  } | null>(null);
  // The app cog opens the fleet. The model picker already knows which machine owns
  // its providers, so its cog opens that machine instead of asking the question again.
  // A provider's own Sign in button also names that provider, so its row is focused (#406).
  const openSettings = useCallback(() => setSettingsDestination({}), []);
  const openProviderSettings = useCallback(
    (providerId?: string) =>
      setSettingsDestination(openTarget ? { providerMachineUrl: openTarget.conn.url, providerId } : {}),
    [openTarget],
  );
  // A locked inherited setting opens the dialog that decides it, in place of its own (#373).
  const openMachineSettings = useCallback((base: string) => {
    setScopedSettings(null);
    setSettingsDestination({ machineUrl: base });
  }, []);
  const openScopedSettings = useCallback((scopedClient: GatewayClient, target: SettingsTarget) => {
    setSettingsDestination(null);
    setScopedSettings({ client: scopedClient, target });
  }, []);
  const [ready, setReady] = useState(false);
  // Set when the sessions screen finds the active gateway unreachable. While it
  // holds a message there is nothing to navigate, so the shell shows Machines
  // only — no Sessions tab, no session list shaped like an error page.
  const [offline, setOffline] = useState<string | null>(null);
  // A Wi-Fi → mobile handoff keeps `navigator.onLine` true, so it does not emit
  // the browser's `online` event. A failed request therefore explicitly kicks
  // address recovery instead of waiting for the next wake event.
  const [compat, setCompat] = useState<Compat | null>(null);
  const [compatNonce, setCompatNonce] = useState(0);
  // The 426 listener is registered once, while its Effect Event always reads
  // whether a re-read is already on its way and the latest verdict. Keeping
  // that verdict in an Effect Event avoids mutating a ref during render.
  const compatRecheckPending = useRef(false);
  const handleGatewayIncompatible = useEffectEvent(() => {
    if (!shouldRereadCompat(compatRecheckPending.current, compat)) return;
    compatRecheckPending.current = true;
    setCompatNonce((n) => n + 1);
  });

  const sessionConn = openTarget?.conn ?? active;
  // Transport identity is the URL/token pair — the only fields `GatewayClient`
  // reads — so renaming a connection's label never tears down the live stream.
  const connUrl = sessionConn?.url ?? '';
  const connToken = sessionConn?.token;
  const client = useMemo(
    () => (connUrl ? new GatewayClient({ url: connUrl, token: connToken }) : null),
    [connUrl, connToken],
  );
  const subscriptions = useMemo(
    () => (client ? new SessionSubscriptionHub(client) : null),
    [client],
  );
  const visibleSid = openTarget?.sid;
  useEffect(() => {
    subscriptions?.setOpenSession(visibleSid);
  }, [subscriptions, visibleSid]);
  // Links to the private domains of the gateway open in the in-app browser.
  usePrivateLinks(client);
  // The apps of the gateway that belong to no session. Only an SDK program opens one.
  const globalApps = useGlobalApps(client, subscriptions);
  const listedApps = useMemo(() => listedGlobalApps(globalApps), [globalApps]);
  // The one global app open over the shell, picked from its header icon.
  const [globalAppId, setGlobalAppId] = useState<string | null>(null);
  const openGlobalApp = useCallback((view: LiveView) => {
    if (canOpenApp(view)) setGlobalAppId(view.id);
  }, []);
  const closeGlobalApp = useCallback(() => setGlobalAppId(null), []);
  // The one hands-free voice of this device, wherever it was started.
  const voice = useLiveVoice();
  const refresh = useCallback(async () => {
    const [connections, primaryConnection] = await Promise.all([
      loadConnections(),
      getPrimaryConnection(),
    ]);
    setConns(connections);
    setPrimary(primaryConnection);
    setActive(primaryConnection);
  }, []);

  const selectMachineAddress = useCallback(
    async (conn: GatewayConn, url: string, pinned: boolean) => {
      // Settings binds the machine whose address was chosen.
      const wasActive = conn.url === active?.url;
      if (url !== conn.url) {
        const named = Boolean(conn.label) && conn.label !== hostOf(conn.url);
        await switchConnectionUrl(conn.url, url, named ? {} : { label: hostOf(url) });
      }
      const saved = await updateConnection(url, { pinned });
      const next = saved.find((c) => c.url === url) ?? { ...conn, url, pinned };
      if (wasActive) setActive(next);
      await refresh();
    },
    [active?.url, refresh],
  );

  const [recoveryNonce, setRecoveryNonce] = useState(0);
  const lastRecoverySweepAt = useRef(0);
  const handleUnreachable = useCallback((message: string | null) => {
    setOffline(message);
    // Deliberately NOT reset when the app reports "reachable" again: screens
    // report both edges, so resetting here let a failing screen alternate
    // null/message and sweep on every single failed request.
    if (!message) return;
    const now = Date.now();
    if (now - lastRecoverySweepAt.current < RECOVERY_SWEEP_MIN_GAP_MS) return;
    lastRecoverySweepAt.current = now;
    setRecoveryNonce((nonce) => nonce + 1);
  }, []);

  const addConnection = useCallback(async (conn: GatewayConn, makeActive = true) => {
    const next = await upsertConnection(conn);
    if (next.length === 1) {
      await Promise.all([setPrimaryUrl(conn.url), setActiveUrl(conn.url)]);
      setPrimary(conn);
    }
    setConns(next);
    setOffline(null);
    setActive(makeActive ? conn : await getPrimaryConnection());
    if (makeActive) setTab('sessions');
  }, []);

  // The desktop app alone: start the gateway of Vis on this computer, then pair with
  // it. With other machines paired, pair only when the person asked for this one.
  // One time for each page load, so a machine that the person removes stays removed.
  const { isGatewayOpen, wantsPairing, gatewayId, gatewayToken } = useLocalEngine();
  const hasPairedLocal = useRef(false);
  useEffect(() => {
    void bootLocalEngine();
  }, []);
  useEffect(() => {
    if (!isGatewayOpen) return;
    // The gateway refuses a saved pairing that has another token: give it the token
    // of this computer. The machine that the person uses does not change.
    const saved = conns.find((conn) => normalizeAddress(conn.url) === LOCAL_GATEWAY_URL);
    if (saved && gatewayToken && saved.token !== gatewayToken) {
      const repaired = { ...saved, token: gatewayToken };
      void updateConnection(saved.url, { token: gatewayToken }).then((next) => {
        setConns(next);
        setPrimary((held) => (held?.url === saved.url ? repaired : held));
        setActive((held) => (held?.url === saved.url ? repaired : held));
      });
      return;
    }
    if (!wantsPairing && (conns.length > 0 || hasPairedLocal.current)) return;
    hasPairedLocal.current = true;
    clearLocalPairing();
    if (isLocalPaired(conns, gatewayId)) return;
    void addConnection({
      url: LOCAL_GATEWAY_URL,
      label: hostOf(LOCAL_GATEWAY_URL),
      ...(gatewayId ? { id: gatewayId } : {}),
      ...(gatewayToken ? { token: gatewayToken } : {}),
    });
  }, [isGatewayOpen, wantsPairing, gatewayId, gatewayToken, conns, addConnection]);

  // The tap must paint the session on the frame it happens on. Remembering the
  // active gateway and the watch list are Capacitor Preferences writes — bridge
  // round trips — and awaiting them BEFORE the state flip is exactly the lag
  // between tapping a row and seeing the transcript. Nothing on this path reads
  // them back, so they are persisted underneath the navigation, not in front of
  // it.
  const activateSession = useCallback(
    (conn: GatewayConn, sid: string, fresh = false, talk?: string, from?: string) => {
      setActive(conn);
      setOpenTarget((current) => nextOpenTarget(current, { conn, sid, fresh, talk, from }));
      void rememberOpenSession(conn.url, sid).catch(() => undefined);
    },
    [],
  );

  // Session switches replace the browser URL. Keep a separate cursor so browser
  // Back still leaves the transcript, and never store credentials in the trail.
  type Visit = Pick<GatewayConn, 'url' | 'id'> & { sid: string; from?: string };
  const [trail, setTrail] = useState<{ visits: Visit[]; index: number }>({ visits: [], index: -1 });
  // The pencil beside the arrows: a new session in the open session's project.
  const [newHere, setNewHere] = useState<{ isBusy: boolean; error: string | null }>({ isBusy: false, error: null });
  const openGatewaySession = useCallback((...args: Parameters<typeof activateSession>) => {
    const [{ url, id }, sid, , , from] = args;
    setTrail((previous) => {
      const current = previous.visits[previous.index];
      if (current?.url === url && current.sid === sid && (!id || !current.id || current.id === id)) return previous;
      const visits = previous.visits.slice(0, previous.index + 1).concat({ url, id, sid, from }).slice(-100);
      return { visits, index: visits.length - 1 };
    });
    activateSession(...args);
  }, [activateSession]);

  function sessionStep(direction: -1 | 1) {
    const { visits, index } = trail;
    for (let i = index + direction; i >= 0 && i < visits.length; i += direction) {
      const visit = visits[i];
      const conn = conns.find((candidate) => visit.id && candidate.id
        ? candidate.id === visit.id : candidate.url === visit.url);
      if (!conn || (openTarget?.sid === visit.sid && openTarget.conn.url === conn.url)) continue;
      return {
        sid: visit.sid,
        url: conn.url,
        open: () => {
          setTrail((current) => ({ ...current, index: i }));
          activateSession(conn, visit.sid, false, undefined, visit.from);
        },
      };
    }
  }
  const previousSession = sessionStep(-1);
  const nextSession = sessionStep(1);
  /** Start a session in the open session's project and open it, as `/new-session` does. */
  async function startNewHere() {
    if (!client || !openTarget || newHere.isBusy) return;
    const { conn, sid } = openTarget;
    setNewHere({ isBusy: true, error: null });
    try {
      const origin = await client.session(sid);
      const created = await client.createSession({
        root: projectPath(origin) || undefined,
        idempotencyKey: `companion:${randomUuid()}`,
      });
      setNewHere({ isBusy: false, error: null });
      if (created.id) openSharedTarget(conn, created.id, true);
    } catch (cause) {
      setNewHere({ isBusy: false, error: (cause as Error).message });
    }
  }
  function returnToSession(conn: GatewayConn, sid: string) {
    if (previousSession?.url === conn.url && previousSession.sid === sid) previousSession.open();
    else openGatewaySession(conn, sid);
  }

  // Opening a session from the LIST is the moment a parked share gets its
  // destination: every door out of that screen — a row, a fresh session, a fork —
  // arrives here. Claiming first is what lets the composer that mounts next take
  // the payload, and what stops the session that merely happened to be open from
  // taking it before the human chose.
  const openSharedTarget = useCallback(
    (conn: GatewayConn, sid: string, fresh = false, hit?: TranscriptSearchTarget) => {
      setSearchLanding(hit ? { pane: paneKey(conn, sid), hit } : undefined);
      claimPendingShare({ gateway: normalizeBase(conn.url), sid });
      closeSearch();
      openGatewaySession(conn, sid, fresh);
    },
    [closeSearch, openGatewaySession],
  );
  // Overlays are screen-scoped, and a navigation can land while one is up: see
  // `isSessionEntered`. Dismissing here covers every way in — list tap, deep
  // link, notification tap, share intake, and the create that finishes after
  // the user has already opened Settings.
  const screen = screenKey(openTarget);
  const shownScreen = useRef(screen);
  useEffect(() => {
    const previous = shownScreen.current;
    shownScreen.current = screen;
    // Going back to the list is the moment a cold start stops owing the
    // transcript: only an app that DIED with one open reopens it.
    if (previous && !screen) void forgetOpenSession().catch(() => undefined);
    if (!isSessionEntered(previous, screen)) return;
    setSettingsDestination(null);
    closeSearch();
  }, [screen, closeSearch]);

  // The pointer measures absence, not reading time: re-stamp it as the app goes
  // to the background, so a relaunch minutes after iOS discarded the WebContent
  // process reopens the transcript that was on screen, however long it was read.
  useEffect(() => {
    if (!openTarget) return;
    const { conn, sid } = openTarget;
    return onAway(() => void rememberOpenSession(conn.url, sid).catch(() => undefined));
  }, [openTarget]);

  // A share sheet drop, an Android `ACTION_SEND`, or a Shortcuts run carries a
  // payload but NO destination — and only the human knows which conversation a
  // voice memo belongs to. So a share opens the LIST, never a session: the
  // fleet list already names every session on every machine, and the yellow +
  // on a project header is the "new session" answer. The payload stays parked
  // until a composer takes it, so choosing slowly never loses it.
  const openSharedSession = useCallback(async () => {
    setSettingsDestination(null);
    setOpenTarget(null);
    setSearching(false);
    setQuery('');
    setOffline(null);
    revealChooser();
    const conn = active ?? (await getPrimaryConnection());
    if (!conn) {
      setTab('connect');
      return;
    }
    setActive(conn);
    setTab('sessions');
  }, [active, revealChooser]);

  // Dropping the share: the staged copies go with it, or a shared memo stays on
  // the device as megabytes nobody asked us to keep.
  const discardShare = useCallback(() => {
    const share = dropPendingShare();
    if (share?.files?.length) void discardSharedFiles(share.files);
  }, []);

  // Stable, so a render of the shell that leaves the list alone skips it (`SessionsList`).
  const openSearch = useCallback(() => setSearching(true), []);
  // One registry for the life of the shell: screens add the verbs that they can run.
  const [commandRegistry] = useState(() => new CommandRegistry());

  // Bumped by every accepted share. A counter, not a flag: two links dropped
  // back to back must both re-route, including the one that arrives while the
  // first is still opening.
  const [shareNonce, setShareNonce] = useState(0);
  const handledShareNonce = useRef(0);

  // Every new payload opens the chooser, including a share from inside Vis.
  // Claimed shares no longer need the chooser. Only recent unclaimed shares
  // from storage steer a launch.
  useEffect(() => {
    let current = peekUnclaimedShare();
    let disposed = false;
    setPendingShare(current);
    const off = onSharedText(() => {
      const share = peekUnclaimedShare();
      if (share && share !== current) setShareNonce((nonce) => nonce + 1);
      current = share;
      setPendingShare(share);
    });
    void hydratePendingShare().then(() => {
      if (disposed) return;
      const share = peekUnclaimedShare();
      current = share;
      setPendingShare(share);
      if (share && Date.now() - (share.at ?? 0) < RESUMABLE_SHARE_MS) {
        setShareNonce((nonce) => nonce + 1);
      }
    });
    return () => {
      disposed = true;
      off();
    };
  }, []);

  // Hash routing: a session is a shareable URL (#/s/<sid>?gw=<gateway-url>).
  // Apply the current hash to view state, and follow browser back/forward and
  // pasted links via `hashchange`. Opening still needs the gateway paired
  // locally (its bearer token is never in the link).
  const applyRoute = useCallback(
    (hash: string) => {
      const route = parseRoute(hash);
      if (route.name === 'session') {
        if (route.app) requestMcpAppOpen(route.sid, route.app);
        const conn = (route.gw && conns.find((c) => c.id === route.gw)) || active;
        if (conn) {
          void openGatewaySession(conn, route.sid);
          return;
        }
        setOpenTarget(null);
        setTab('connect');
        return;
      }
      setOpenTarget(null);
      setTab(route.name === 'connect' ? 'connect' : 'sessions');
    },
    [conns, active, openGatewaySession],
  );

  // Apply the initial hash once connections are loaded, then track hashchange.
  const [routeApplied, setRouteApplied] = useState(false);
  // True only while a history entry WE pushed (the list → session step) is on
  // top of the stack. Nothing else may be popped: a session reached by deep link
  // or cold start has no entry of ours beneath it, and going back from there
  // would leave the app.
  const pushedSessionRef = useRef(false);
  useEffect(() => {
    if (!ready) return;
    if (!routeApplied) {
      // Adopting the address bar IS synchronising from an external system, and it
      // happens exactly once per load — not a cascading render. But a cold
      // relaunch after iOS killed the WebContent process (Capacitor #7810/#7905)
      // reboots from capacitor://localhost's blank hash, not the previous
      // address bar — so a route-less cold start here does NOT mean "go to the
      // list", it means "we lost the address bar". Reopen the transcript that
      // was on screen when the app died, and only that: a launch long after it
      // was last seen, one whose gateway is known to be dark, and one after the
      // user had already gone back to the list all start on the list.
      const hash = window.location.hash;
      if (!hash && active) {
        void loadOpenSession().then(
          (open) => {
            const conn = open && resumableConnection(open, conns);
            if (open && conn) openGatewaySession(conn, open.sid);
            else applyRoute(hash);
          },
          () => applyRoute(hash),
        ).finally(() => setRouteApplied(true));
      } else {
        applyRoute(hash);
        setRouteApplied(true);
      }
    }
    const onHash = () => {
      // Any arrival at a non-session URL (our own pop, browser back, a pasted
      // link) means our pushed entry is gone from the top.
      if (parseRoute(window.location.hash).name !== 'session') pushedSessionRef.current = false;
      applyRoute(window.location.hash);
    };
    window.addEventListener('hashchange', onHash);
    return () => window.removeEventListener('hashchange', onHash);
  }, [ready, routeApplied, applyRoute, active, conns, openGatewaySession]);

  // Reflect view state back into the URL so the address bar is always shareable.
  useEffect(() => {
    if (!ready || !routeApplied) return;
    // Prefer the freshest captured gateway id (backfilled after open) over the
    // one snapshotted into openTarget, so the shareable URL cleans up in place.
    const gwId = conns.find((c) => c.url === openTarget?.conn.url)?.id ?? openTarget?.conn.id;
    const desired = openTarget
      ? sessionHash(openTarget.sid, gwId)
      : tabHash(tab === 'connect' ? 'connect' : 'sessions');
    const current = window.location.hash || '#/';
    if (current === desired) return;
    // Opening a session is this app's ONE forward navigation, so it is the one
    // that earns a history entry. Rewriting every route in place left the stack
    // empty, which is why Android's back gesture quit the app from inside a
    // session instead of returning to the list. Everything else — tab switches,
    // the gateway id backfilled into an already-open session — still rewrites
    // the current entry, so back never walks through cosmetic URL repairs.
    if (openTarget && parseRoute(current).name !== 'session') {
      history.pushState(null, '', desired);
      pushedSessionRef.current = true;
      return;
    }
    history.replaceState(null, '', desired);
  }, [openTarget, tab, ready, routeApplied, conns]);

  // Leaving a session is a history STEP, not a state reset: entering pushed an
  // entry, so popping it is what keeps the address bar, the back gesture and the
  // in-app arrow telling the same story. With no entry of ours on top (deep
  // link, cold start) the state flip is the whole navigation.
  const leaveSession = useCallback(() => {
    if (pushedSessionRef.current) {
      pushedSessionRef.current = false;
      history.back();
      return;
    }
    setOpenTarget(null);
  }, []);

  // System Back opens the parent reported by the session, or the list.
  const [parents, setParents] = useState<Readonly<Record<string, string | null>>>({});
  const reportParent = useCallback((sid: string, parentId: string | null) => {
    setParents((known) => (known[sid] === parentId ? known : { ...known, [sid]: parentId }));
  }, []);
  // Keep the parent mounted on phones so returning preserves its scroll position.
  const openKey = openTarget ? paneKey(openTarget.conn, openTarget.sid) : null;
  const [freshKeys, setFreshKeys] = useState<ReadonlySet<string>>(() => new Set());
  if (openTarget?.fresh && openKey && !freshKeys.has(openKey)) setFreshKeys(new Set(freshKeys).add(openKey));
  if (!openTarget && freshKeys.size > 0) setFreshKeys(new Set());
  const [lastPaneKey, setLastPaneKey] = useState<string | null>(null);
  if (openKey && openKey !== lastPaneKey) setLastPaneKey(openKey);
  // Until the snapshot arrives, the opener is the pane waiting underneath.
  const parentSid = openTarget
    ? openTarget.sid in parents ? parents[openTarget.sid] : (openTarget.from ?? null)
    : null;
  function goBack() {
    if (openTarget && parentSid) returnToSession(openTarget.conn, parentSid);
    else leaveSession();
  }

  // Android's hardware/gesture back. Registering a listener REPLACES Capacitor's
  // default, which is `history.back()` — the thing that did nothing here. One
  // handler for the whole shell: dismiss what is on top, then walk the shell
  // back, and only leave the app from the root. Kept in a ref so the native
  // listener is registered once instead of re-crossing the bridge per render.
  const backRef = useRef<() => void>(() => {});
  useEffect(() => {
    let removed = false;
    let sub: { remove: () => void } | null = null;
    try {
      void CapacitorApp.addListener('backButton', () => backRef.current())
        .then((handle) => {
          if (removed) handle.remove();
          else sub = handle;
        })
        .catch(() => undefined);
    } catch {
      /* plugin unavailable */
    }
    return () => {
      removed = true;
      sub?.remove();
    };
  }, []);

  useEffect(() => {
    // Keep the splash bounded while the stored gateways are restored.
    let revealed = false;
    const reveal = () => {
      if (revealed) return;
      revealed = true;
      setReady(true);
    };
    const timer = window.setTimeout(reveal, BOOT_REVEAL_MS);
    // A `vis-agent web` launch saves its gateway first, and the app opens on it.
    const boot = async () => {
      if (!launch) return refresh();
      try {
        const conn = await connectWebLaunch(window.location.origin, launch);
        await refresh();
        setActive(conn);
        setTab('sessions');
        // The first route reads the address: a launch that names a session opens it.
        if (launch.open) window.history.replaceState(window.history.state, '', launch.open);
      } catch (error) {
        await refresh();
        setLaunchNotice(error instanceof Error ? error.message : String(error));
        // The first route reads the address, so name Machines there too.
        window.history.replaceState(window.history.state, '', tabHash('connect'));
        setTab('connect');
      }
    };
    void boot().finally(reveal);
    return () => window.clearTimeout(timer);
  }, [refresh, launch]);

  // The palette is STATIC CSS shipped with the app, so the first frame paints from
  // one stored id — no gateway is asked, and none can repaint this device. That
  // frame is `index.html` + `paintStoredTheme()`; this is only the reconcile with
  // the DURABLE store, which still holds the preference after a webview data
  // reset wiped the localStorage mirror. It repaints nothing when they agree.
  useEffect(() => {
    void getThemePref().then((pref) => {
      paintThemePref(pref);
    });
  }, []);

  // Deep-linked pairing: vis://gateway?url=…&token=…
  // Deep-linked session: vis://s/<sid>?gw=<id> — the shareable form on native,
  // where the WebView origin (capacitor://localhost) is not an openable URL.
  // Shared drop: vis://share?url=…&text=…&title=… — the single shape the iOS
  // share extension, the Android SEND filter and the Shortcuts action all
  // rewrite whatever they were handed into.
  useEffect(() => {
    let dispose = () => {};
    void onPairingLink(async (url) => {
      const parsed = parsePairing(url);
      if (parsed) {
        const connections = await loadConnections();
        const address = normalizeAddress(parsed.url);
        // Reopening a pairing link must not reconfigure an imported machine,
        // including one whose selected address has changed since the import.
        if (connections.some((conn) => mergeAddresses([conn.url], conn.alts).includes(address)))
          return;
        // Keep alternatives so a new pairing can recover on another network.
        await addConnection(parsed);
        return;
      }
      const shared = parseShareLink(url);
      if (shared) {
        // Park it BEFORE navigating: a link the user handed us must not depend
        // on this app managing to reach a composer in this launch.
        receiveSharedText(shared);
        return;
      }
      const talk = parseTalkLink(url);
      if (talk) {
        setTalkIntent(talk);
        return;
      }
      const hash = parseSessionDeepLink(url);
      // Route through the hash so a cold start and a warm resume take the same
      // path as a pasted web link (and browser back still works).
      if (hash) window.location.hash = hash;
    }).then((d) => (dispose = d));
    return () => dispose();
  }, [addConnection]);

  // Show the destination chooser after the initial route has been applied:
  // routing earlier would be overwritten by the hash we booted with.
  useEffect(() => {
    if (!shareNonce || !routeApplied || shareNonce === handledShareNonce.current) return;
    handledShareNonce.current = shareNonce;
    // The banner shows before this effect runs. A tap in that time names the
    // destination: do not go back to the list.
    if (!peekUnclaimedShare()) return;
    void openSharedSession();
  }, [shareNonce, routeApplied, openSharedSession]);

  // Version handshake, once per gateway. `/healthz` stays open even to a client
  // the gateway refuses to serve, so a protocol mismatch can explain itself
  // instead of surfacing as a stream of payloads neither side can read. An
  // unreachable gateway yields no verdict — that is a connection problem, and
  // the screens below already report it.
  useEffect(() => {
    if (!client) {
      setCompat(null);
      return;
    }
    const ctrl = new AbortController();
    void client.health(ctrl.signal, compatNonce ? 0 : BOOT_HEALTH_MAX_AGE_MS).then((health) => {
      if (!ctrl.signal.aborted) setCompat(compatFromHealth(health));
    }).catch(() => {
      if (!ctrl.signal.aborted) setCompat(null);
    }).finally(() => {
      compatRecheckPending.current = false;
    });
    return () => ctrl.abort();
  }, [client, connUrl, compatNonce]);

  // The verdict above is read at CONNECT time, but a gateway can raise its
  // protocol floor under a running app — someone updates Vis on the machine and
  // bounces the daemon. The first 426 is the only notice we get, so it re-reads
  // the verdict; `/healthz` answers regardless of protocol (it is exempt from
  // the gate) precisely so this question stays answerable after the refusal.
  //
  // ONCE per episode, though. A refused gateway refuses EVERYTHING, so every
  // poller, prefetch and retry in flight reports the same 426 within the same
  // second — re-asking for each would answer one storm with another. The first
  // refusal is the whole story for a settled incompatible verdict.
  useEffect(() => onGatewayIncompatible(handleGatewayIncompatible), []);

  // ── Address preference ──────────────────────────────────────────
  // One gateway answers on several addresses at once (Tailscale, LAN, tunnel,
  // loopback) and they are NOT equal: pairing happens standing next to the
  // machine, where the LAN address replies first — and that address dies the
  // moment the phone leaves the house. So for the ACTIVE gateway the app
  //   1. refreshes the known address list FROM the gateway (`/v1/capabilities`
  //      advertises them), so an app paired on the LAN can still learn the
  //      tailnet address without re-scanning a QR, and
  //   2. moves itself onto a more durable address as soon as that one answers.
  // A hand-picked address is never changed while it works, and loopback is never
  // left behind — see `lib/endpoints.ts`. On the gateway's OWN machine the
  // desktop window moves the other way, ONTO loopback (#277).
  const activeUrl = active?.url ?? '';
  const activeToken = active?.token;
  const activePinned = active?.pinned ?? false;
  const activeLabel = active?.label;
  const activeId = active?.id;
  const knownAltsKey = (active?.alts ?? []).join(' ');
  useEffect(() => {
    if (!activeUrl) return;
    let cancelled = false;
    let ctrl = new AbortController();

    const run = async () => {
      ctrl.abort();
      ctrl = new AbortController();
      const signal = ctrl.signal;
      const creds = { url: activeUrl, token: activeToken };
      let advertised: string[] = [];
      let activeResponded = false;
      try {
        const { addresses } = await new GatewayClient(creds).capabilities(signal, { force: true });
        if (addresses != null) advertised = addresses;
        activeResponded = true;
      } catch {
        // An address can disappear while the device remains online (for example,
        // during Wi-Fi → mobile handoff). Probe the stored alternatives below.
      }
      if (cancelled) return;
      // What the gateway advertises is authoritative when it answers at all:
      // an address it no longer serves — a stale DHCP lease, a tailnet IP from
      // a machine that was re-imaged — has to disappear instead of lingering
      // forever as an unreachable row nobody can delete.
      const known = advertised.length
        ? mergeAddresses([activeUrl], advertised)
        : mergeAddresses([activeUrl], knownAltsKey.split(' '));
      if (known.join(' ') !== knownAltsKey) {
        await updateConnection(activeUrl, { alts: known });
        if (cancelled) return;
        setConns(await loadConnections());
      }
      // A pinned address stays preferred while it works, but it must not turn a
      // temporary network change into a permanent dead connection.
      if (activePinned && activeResponded) return;
      // An address that has gone silent is not asked again on every wake: the
      // list holds LAN addresses from other networks and machines that were
      // re-imaged, and each of them costs a probe (`lib/reachability.ts`).
      // The desktop window runs ON the gateway's machine, so there loopback is
      // the best address there is: it needs no LAN interface, so no firewall can
      // refuse it and no Wi-Fi change can take it away. Everywhere else the
      // durability order stands, where loopback means the device itself.
      const preference = { sameMachine: Boolean(desktopInvoke()) };
      const candidates = (
        activeResponded ? known.filter((url) => isUpgrade(url, activeUrl, preference)) : known
      ).filter((url) => isProbeDue(url));
      if (!candidates.length) return;
      // An answer proves only that SOME gateway listens there, and `/healthz`
      // needs no token. So an address is taken only when the gateway answering
      // there reports the instance id this machine has: identity, not
      // reachability. Loopback needs that proof even when the id is not saved yet
      // (#277), and any other address needs it once the id is known (#397).
      const wantsLoopback =
        preference.sameMachine && candidates.some((url) => reachOf(url) === 'loopback');
      const selfId =
        activeId ?? (wantsLoopback ? await new GatewayClient(creds).identify(signal) : null);
      if (cancelled) return;
      const reachable = (
        await Promise.all(
          candidates.map(async (url) => {
            const client = new GatewayClient({ ...creds, url });
            const answered =
              reachOf(url) === 'loopback'
                ? Boolean(selfId) && (await client.identify(signal)) === selfId
                : (await client.ping(signal).catch(() => false)) &&
                  (!selfId || (await client.identify(signal)) === selfId);
            // An aborted probe says nothing about the address: this effect
            // re-runs whenever the pairing changes.
            if (signal.aborted) return null;
            if (answered) noteReachable(url);
            else noteUnreachable(url);
            return answered ? url : null;
          }),
        )
      ).filter((url): url is string => url !== null);
      const chosen = bestAddress(reachable, preference);
      if (cancelled || !chosen) return;
      // The capabilities request failed but its follow-up ping won: the original
      // address recovered before failover completed, so simply restore the UI.
      if (chosen === activeUrl) {
        setOffline(null);
        return;
      }
      // A machine the user renamed keeps its name across an address switch; an
      // auto-derived host label follows the address it describes.
      const named = Boolean(activeLabel) && activeLabel !== hostOf(activeUrl);
      // THE PIN DOES NOT TRAVEL. It records the address a human picked BY NAME,
      // and this move is the app's own: carrying it would leave the row saying
      // `Pinned` about an address nobody chose, and would freeze the app there —
      // a pin outranks the durability order, so no better address is taken
      // afterwards either. A pin the app could not honour is released here.
      await switchConnectionUrl(activeUrl, chosen, {
        pinned: false,
        ...(named ? {} : { label: hostOf(chosen) }),
      });
      if (cancelled) return;
      setOffline(null);
      await refresh();
    };

    void run();
    // A resumed app is often on a different network than when it was suspended,
    // which is exactly when the durable address becomes reachable (or the LAN
    // one stops being).
    const off = onWakeThrottled(RECOVERY_WAKE_MIN_GAP_MS, () => void run());
    // A different network is the one signal that revives every silent address
    // at once, so it clears the backoff and sweeps immediately.
    const onNetworkChange = () => {
      forgetUnreachableAddresses();
      void run();
    };
    window.addEventListener('online', onNetworkChange);
    return () => {
      cancelled = true;
      ctrl.abort();
      window.removeEventListener('online', onNetworkChange);
      off();
    };
  }, [
    activeUrl,
    activeToken,
    activePinned,
    activeLabel,
    activeId,
    knownAltsKey,
    recoveryNonce,
    refresh,
  ]);

  // Native push is a PER-GATEWAY choice, so the sweep is per gateway: every
  // paired machine is brought in line with ITS OWN switch (that gateway's
  // settings ▸ Notifications), not just the one the app happens to have open.
  // Re-asserting both directions is what keeps the choice true over time — the
  // OS rotates this device's token, and a "stop" made while a machine was
  // unreachable has to land eventually. Registration only refreshes a permission
  // the user ALREADY granted — the app never prompts on launch, and the web
  // build no-ops.
  const pairedKey = conns.map((c) => `${c.url}\u0000${c.token ?? ''}`).join('\n');
  const notifyTargets = useMemo<GatewayConn[]>(
    () =>
      pairedKey
        .split('\n')
        .filter(Boolean)
        .map((row) => {
          const [url, token] = row.split('\u0000');
          return { url, token: token || undefined };
        }),
    [pairedKey],
  );
  useEffect(() => {
    if (!isPushSupported()) return;
    // The channel must exist before the first alert can land: Android posts
    // nothing without one, and Firebase's own fallback is the unnamed
    // "Miscellaneous" row at default importance.
    void ensureAndroidChannel();
    let cancelled = false;
    // Which name this device is filed under is the gateway's answer, not ours:
    // a machine with no signing key of its own is handed a relay grant instead
    // of a token (see lib/relay.ts).
    const revoke = (conn: GatewayConn, tok: string) =>
      unregisterFromPush(tok, new GatewayClient(conn).pushTarget());
    const sweep = async () => {
      const permission = await pushPermission();
      // An OS that silenced this app answers for the whole fleet at once, and
      // answers it without asking a single machine anything.
      const isBlocked = permission === 'denied';
      let token = cachedPushToken() ?? '';
      if (permission === 'granted') {
        try {
          token = await acquirePushToken();
        } catch {
          // An OS that withheld the token is not a reason to degrade the session
          // UI — and a machine this device was taken off is still named by the
          // relay grant it was registered under, which is stored on this device.
        }
      }
      if (cancelled) return;
      // What is OWED comes first: a machine that was forgotten is no longer in
      // the swept set, so this is the only thing left that can stop it pushing.
      await drainPushRevocations(token, revoke, () => cancelled);
      if (cancelled || notifyTargets.length === 0) return;
      const ids = await registeredIds(token);
      if (cancelled) return;
      await syncFleetPush(
        notifyTargets,
        {
          // The one request each machine is asked for. It is also what the
          // notifications row and its push banners are painted from, so opening
          // that machine's Settings on top of this sweep asks it nothing.
          read: (conn) => new GatewayClient(conn).devices(),
          register: async (conn) => {
            // The OS withheld the token this run: there is nothing to hand over,
            // and an empty id must never be posted. The next wake tries again.
            if (!token) throw new Error('This device has no push token yet.');
            await registerForPush(deviceRegistration(token), new GatewayClient(conn).pushTarget());
          },
          unregister: (conn) => unregisterFromPush(token, new GatewayClient(conn).pushTarget()),
          // A relay grant nearing its expiry is the one reason to write to a
          // machine that already agrees — and this device can tell on its own.
          isRenewalDue: async (_conn, push) => {
            const relayUrl = relayUrlFor(push, pushPlatform());
            return relayUrl ? !(await isGrantFresh(relayUrl, token)) : false;
          },
        },
        ids.map(maskToken),
        isBlocked,
        () => cancelled,
      );
    };
    void sweep();
    // A switch flipped while its machine was unreachable is stored but not yet
    // asserted, and waking is exactly when that machine tends to come back.
    const off = onWakeThrottled(PUSH_SWEEP_WAKE_MIN_GAP_MS, () => void sweep());
    return () => {
      cancelled = true;
      off();
    };
  }, [notifyTargets]);

  useEffect(() => {
    if (!isWebNotificationsPlatform()) return;
    void registerWebServiceWorker().catch(() => undefined);
  }, []);

  // Existing permission and subscriptions are enough to restore background delivery;
  // never prompt on launch. The service worker owns the notification, not this tab.
  useEffect(() => {
    if (!isWebNotificationsPlatform()) return;
    let cancelled = false;
    const sweep = async () => {
      // A browser that was taken off a gateway has to be taken off it THERE:
      // the subscription lives on the machine, and a forgotten machine is not
      // swept any more.
      await drainWebPushRevocations(() => cancelled);
      if (cancelled || notifyTargets.length === 0) return;
      await syncWebPushRegistrations(notifyTargets, () => cancelled);
    };
    void sweep();
    const off = onWakeThrottled(PUSH_SWEEP_WAKE_MIN_GAP_MS, () => void sweep());
    return () => {
      cancelled = true;
      off();
    };
  }, [notifyTargets]);

  // A notification tap is a HANDOFF across a cold start, so it is PARKED, not
  // handled where it lands: Capacitor retains the tap until the first listener
  // consumes it, and that listener attaches on the first render — before the
  // saved machines are read back and before the launch route is applied. The
  // handler used to read the active gateway right there, find none, and return,
  // consuming the tap: the notification opened the app on the session list and
  // the session it was about never appeared. See `lib/push-intent.ts`.
  const [pushIntent, setPushIntent] = useState<PushIntent | null>(null);
  useEffect(() => {
    // Mount-once on purpose: re-subscribing whenever the active gateway changes
    // leaves a window with no listener attached, which is where the retained
    // launch tap arrives.
    return onPushTap((tap) => {
      // The OS may suspend us with the software keyboard up and never deliver its
      // hide event. Reclaim the full shell before routing; otherwise the old
      // keyboard-height pin survives into the notification's destination.
      reclaimViewportForExternalNavigation();
      const intent = pushIntentFrom(tap, Date.now());
      if (intent) setPushIntent(intent);
    });
  }, []);

  // Drain the parked tap as soon as the launch route is applied AND a gateway
  // exists to open it on — both of which arrive after the tap during a cold
  // start. Re-evaluated on every state change that could unblock it.
  useEffect(() => {
    if (!pushIntent) return;
    const outcome = resolvePushIntent(pushIntent, {
      isRouteApplied: routeApplied,
      conns,
      active,
      now: Date.now(),
    });
    if (outcome.action === 'wait') return;
    setPushIntent(null);
    if (outcome.action === 'open') openGatewaySession(outcome.conn, outcome.sid);
  }, [pushIntent, routeApplied, conns, active, openGatewaySession]);

  // The Action Button (`Talk to Vis`): open the session of the link, or a new one,
  // and request hands-free voice there. Like a parked tap, it waits for the route.
  useEffect(() => {
    if (!talkIntent || !routeApplied || conns.length === 0) return;
    const link = talkIntent;
    setTalkIntent(null);
    const conn = talkConnection(link, conns, primary ?? active);
    if (!conn) return;
    if (link.session !== 'new') {
      openGatewaySession(conn, link.session, false, link.nonce);
      return;
    }
    void new GatewayClient(conn)
      .createSession({ channel: 'web', idempotencyKey: `talk-${link.nonce}` })
      .then((session) => {
        if (session.id) openGatewaySession(conn, session.id, true, link.nonce);
      })
      .catch((error: unknown) => setOffline(error instanceof Error ? error.message : String(error)));
  }, [talkIntent, routeApplied, conns, primary, active, openGatewaySession]);

  const syncedOrder = useRef<string | null>(null);
  // Primary owns the fleet order. Failures keep the last durable answer, and retries
  // never derive positions from health or response timing.
  // eslint-disable-next-line react-doctor/no-set-state-after-await-in-effect -- Cleanup aborts the read before it can update the machine list.
  useEffect(() => {
    const owner = conns.find((conn) => conn.url === primary?.url);
    if (!owner?.id) return;
    const primaryId = owner.id;
    const members = conns.flatMap((conn) => conn.id ? [conn.id] : []);
    const key = JSON.stringify([primaryId, owner.url, owner.token, [...members].sort()]);
    if (syncedOrder.current === key) return;
    const ctrl = new AbortController();
    let busy = false;
    const sync = async () => {
      if (busy || ctrl.signal.aborted || syncedOrder.current === key) return;
      busy = true;
      await (async () => {
        try {
          const ids = await new GatewayClient(owner).machineOrder(members, ctrl.signal);
          if (ctrl.signal.aborted) return;
          await saveMachineOrder(primaryId, ids);
          const next = await loadConnections();
          if (!ctrl.signal.aborted) {
            syncedOrder.current = key;
            if (next.some((conn, index) => conn.url !== conns[index]?.url)) setConns(next);
          }
        } catch {
          // The cached server order remains usable offline; retry on wake or reconnect.
        }
      })().finally(() => {
        busy = false;
      });
    };
    // Pairing changes the membership. Wake and online only retry a failed sync.
    void sync();
    const retry = () => void sync();
    window.addEventListener('online', retry);
    const unwatch = onWake(retry);
    return () => {
      ctrl.abort();
      window.removeEventListener('online', retry);
      unwatch();
    };
  }, [conns, primary?.url]);

  // Each paired gateway reports its stable id and its machine name in `/healthz`.
  // The id lets a shareable link name its gateway without the gateway URL. The
  // name is what the machine list shows when no label was typed on this device.
  // Read both when the paired machines change, when the app wakes and when a
  // setting changes on one of them, and save only what differs.
  const [identityNonce, setIdentityNonce] = useState(0);
  const pairedBases = conns.map((c) => normalizeBase(c.url)).join('\n');
  useEffect(() => {
    const read = () => setIdentityNonce((n) => n + 1);
    const stops = pairedBases
      .split('\n')
      .filter(Boolean)
      .flatMap((base) => [onSettingChange(base, read), onSettingsChanged(base, read)]);
    stops.push(onWake(read));
    return () => stops.forEach((stop) => stop());
  }, [pairedBases]);
  useEffect(() => {
    let cancelled = false;
    const ctrl = new AbortController();
    void (async () => {
      const paired = await loadConnections();
      const patches = await Promise.all(
        paired.map(async (conn) =>
          // The compatibility handshake may have just answered for this address.
          identityPatch(conn, await new GatewayClient(conn).health(ctrl.signal, BOOT_HEALTH_MAX_AGE_MS).catch(() => null)),
        ),
      );
      if (cancelled || patches.every((patch) => !patch)) return;
      for (const [index, patch] of patches.entries())
        if (patch) await updateConnection(paired[index]!.url, patch);
      if (!cancelled) await refresh();
    })();
    return () => {
      cancelled = true;
      ctrl.abort();
    };
  }, [pairedKey, identityNonce, refresh]);

  useEffect(() => () => subscriptions?.dispose(), [subscriptions]);

  // The visual-viewport pin is owned by <Shell> below. Owning it there (instead of in
  // this component) means a keyboard or rotation frame re-renders only <Shell>'s root,
  // not this whole tree and not the multi-thousand-line session screen. Rotation is
  // coordinated imperatively in lib/viewport.ts without stamping a class on <html>.

  // A media query is a runtime fact, read here so every render asks it once.
  const isDesk = useDeskRail();

  // A session already open keeps its own screen; the offline gate is about the
  // list, not about the transcript you are reading.
  const blocked = !!offline && !openTarget;
  const hasConn = conns.length > 0 && !!active && !blocked;
  const isIncompatible = !!sessionConn && !!compat && !compat.isCompatible;

  // One decision drives both halves of the shell: which screen fills it, and
  // therefore whether the shell still owns the header and the tab bar. Deciding
  // those apart is what let a session opened from a notification — a cold start
  // parks the shell on `connect` before the saved machines load — render the
  // Machines screen stripped of its chrome, riding under the status bar.
  const shellView = shellScreen({
    isSessionOpen: !!openTarget,
    isSessionReady: !!client && !!subscriptions,
    isIncompatible,
    hasConn,
    tab,
  });

  useEffect(() => {
    backRef.current = () => {
      // WHAT STANDS ON TOP GOES FIRST. An opened run, a document, the artifact sheet,
      // any dialog — that is the place the reader is IN, so back takes it down rather
      // than the session underneath it, exactly as a finger drawn in from its left
      // edge does. A layer says it is up while it is up (`lib/edge-back`).
      if (dismissTopLayer()) return;
      if (settingsDestination) {
        setSettingsDestination(null);
        return;
      }
      if (openTarget) {
        goBack();
        return;
      }
      if (tab !== 'sessions' && conns.length > 0 && active) {
        setTab('sessions');
        return;
      }
      try {
        void CapacitorApp.exitApp().catch(() => undefined);
      } catch {
        /* web build: nothing to exit */
      }
    };
  });

  const machineActions = useMemo(() => (
    <SessionActions onAppSettings={openSettings} />
  ), [openSettings]);
  // Cmd/Ctrl+F opens the one search; the open session's hits stand first in it.
  useFindKey(ready && routeApplied && conns.length > 0 && !!active ? openSearch : null);
  if (!ready) return <Splash />;

  // THE DESK SPLITS THE SHELL: the list is a sidebar and the transcript, or the
  // empty pane that waits for one, fills the rest. The decision is `lib/shell`'s;
  // the width is read here because a media query is a runtime fact. The sidebar
  // can be put away, and then whichever of the two is open takes the whole shell.
  const canSplit = isShellSplit(shellView, isDesk);
  // The search stands in the sidebar, so a hidden sidebar shows while it is open.
  const isSidebarUp = isSidebarShown || searching;
  const isSplit = isShellSplit(shellView, isDesk, isSidebarUp);
  const isChromeVisible = isShellChromeVisible(shellView, isDesk);
  // Keep the fleet list alive while Machines is open, not only while a session is open.
  // Changing tabs should change visibility, never the list's component identity: its cached
  // rows, scope, scroll position, and expanded projects are already the user's frame.
  const sessionsMounted = routeApplied && conns.length > 0 && !!active;
  const sessionsVisible = isSplit ||
    (!openTarget && shellView === 'sessions' && (!isDesk || isSidebarUp));
  // Voice that runs in a session that is not on screen keeps a way back and a way out.
  const voiceConn = voice && conns.find((conn) => normalizeBase(conn.url) === voice.base);
  const isVoiceDocked =
    isLiveVoiceActive(voice) &&
    !(shellView === 'session' && openTarget && isLiveVoiceOf(voice, normalizeBase(openTarget.conn.url), openTarget.sid));
  // The pane under the open one: its parent, or until that is known, the session that opened it.
  const isScreenUp = shellView === 'session' && !!openTarget && !!client && !!subscriptions;
  // LIKE CODEX. On a desk with the sidebar up, the toggle and the arrows stand in the
  // sidebar's top band beside the traffic lights, under them the name of the app, and the
  // pane band holds only the title. With the sidebar put away they move to the pane band,
  // and the pencil there starts a new session.
  const isRailUp = canSplit && isSidebarUp;
  const arrows = (
    <>
      <Button size="icon" variant="ghost" aria-label="Previous session" title="Previous session"
        className="disabled:[&_svg]:opacity-40" disabled={!isScreenUp || !previousSession} onClick={previousSession?.open}>
        <KeyArrowIcon direction="left" className="size-4" />
      </Button>
      <Button size="icon" variant="ghost" aria-label="Next session" title="Next session"
        className="disabled:[&_svg]:opacity-40" disabled={!isScreenUp || !nextSession} onClick={nextSession?.open}>
        <KeyArrowIcon direction="right" className="size-4" />
      </Button>
    </>
  );
  const sidebarToggle = (
    <SidebarToggle className="w-auto! pl-3 mouse:w-auto!" open={isSidebarShown} onOpenChange={toggleSidebar} />
  );
  const navigation = isRailUp ? undefined : (
    <div data-window-top data-tauri-drag-region className={`flex shrink-0 items-center gap-2 window-top:pl-20 ${canSplit ? '' : 'pl-3'}`}>
      {canSplit ? (
        sidebarToggle
      ) : (
        <Button size="icon" variant="ghost" aria-label="Back to sessions" onClick={leaveSession}>
          <SidebarIcon className="size-4" aria-hidden />
        </Button>
      )}
      {arrows}
      {canSplit && (
        <Button size="icon" variant="ghost" aria-label="New session" aria-busy={newHere.isBusy || undefined}
          title={newHere.error ?? 'New session in this project'}
          className="disabled:[&_svg]:opacity-40" disabled={!isScreenUp || newHere.isBusy} onClick={() => void startNewHere()}>
          {newHere.isBusy ? (
            <LoadingIcon className="size-4" />
          ) : newHere.error ? (
            <AlertIcon className="size-4 text-err-ink" />
          ) : (
            <NewSessionIcon className="size-4" />
          )}
        </Button>
      )}
    </div>
  );
  const railTop = isRailUp && (
    <div className="shrink-0 bg-panel-2">
      <div data-window-band data-window-top data-tauri-drag-region className="flex min-h-11 items-center gap-2 mouse:min-h-9 window-top:min-h-12 window-top:pl-20">
        {sidebarToggle}
        {arrows}
      </div>
      <AppNameRow onSettings={openSettings} onMachines={() => setTab('connect')} onSearch={sessionsMounted ? openSearch : null} />
    </div>
  );
  const underSid = !canSplit && isScreenUp && parentSid !== openTarget?.sid ? parentSid : null;
  const panes: { key: string; target: typeof openTarget; isTop: boolean }[] = [];
  if (underSid && openTarget)
    panes.push({ key: paneKey(openTarget.conn, underSid), target: { conn: openTarget.conn, sid: underSid }, isTop: false });
  const topKey = isScreenUp ? openKey : lastPaneKey;
  if (topKey) panes.push({ key: topKey, target: isScreenUp ? openTarget : null, isTop: true });
  const listBox = sessionListBox({
    screen: shellView,
    isVisible: sessionsVisible,
    canSplit,
    isSplit,
  });

  return (
    <CommandProvider registry={commandRegistry}>
    <OpenMachineSettings.Provider value={openMachineSettings}>
      <OpenScopedSettings.Provider value={openScopedSettings}>
        {/* The shell's own verbs for the C-x keys and the command palette. */}
        <ShellCommands
          handlers={{
            'show-sessions': sessionsMounted && openSearch,
            'switch-project': canSplit && toggleSidebar,
            settings: openSettings,
          }}
        />
        <CommandSurface />
        <Shell>
          {isChromeVisible && (
            <Header
              // There is nothing to search until a session list stands behind the dialog.
              onSearch={sessionsMounted ? openSearch : null}
              globalApps={{ apps: listedApps, openId: globalAppId, onOpen: openGlobalApp }}
            />
          )}
          {isVoiceDocked && voice && (
            <LiveVoiceDock
              voice={voice}
              onOpen={voiceConn ? () => openGatewaySession(voiceConn, voice.sid) : null}
            />
          )}

          <main
            className={`h-full min-h-0 min-w-0 w-full flex-1 overflow-x-hidden overscroll-contain ${canSplit ? 'flex' : ''} ${shellView === 'session' ? 'overflow-hidden' : 'overflow-y-auto'}`}
          >
            {/* THE DESK'S SIDEBAR. On a phone the list is a screen the transcript replaces;
                on a desk it has one fixed width of 26rem, so the list
                is up in BOTH shell states and the same mounted component simply changes
                width — its scroll, scope and folds are the reader's frame either way. */}
            {sessionsMounted && (
              <div
                className={railTop ? `${listBox.className} flex flex-col` : listBox.className}
                aria-hidden={!sessionsVisible || undefined}
              >
                {railTop}
                <div className={railTop ? 'relative min-h-0 flex-1' : 'contents'}>
                <SessionsList
                  conns={conns}
                  primary={primary}
                  machineActions={machineActions}
                  isVisible={sessionsVisible}
                  query={query}
                  onQuery={setQuery}
                  subscriptions={subscriptions}
                  onUnreachable={handleUnreachable}
                  onOpen={openSharedTarget}
                  // WHICH ROW THE TRANSCRIPT BELONGS TO. On a desk the list stands beside
                  // the session it opened, so that row wears the open session's mark.
                  openSession={openTarget}
                  // A parked share turns this list into the chooser it already is:
                  // the row the human taps IS the destination.
                  share={pendingShare}
                  onDiscardShare={discardShare}
                  // The list's own way into the search dialog: a pull at the top of it
                  // opens the same door the app bar's glass is — so while the dialog is
                  // already open, the gesture has nothing left to open and stands down.
                  onSearch={searching ? null : openSearch}
                  isSearchOpen={searching}
                  onCloseSearch={closeSearch}
                />
                </div>
              </div>
            )}
            {shellView === 'connect' && (
              <ConnectScreen
                conns={conns}
                active={active}
                primary={primary}
                onAdd={addConnection}
                onSettings={openSettings}
                offlineError={blocked ? offline : null}
                notice={launchNotice}
                onDismissNotice={() => setLaunchNotice(null)}
                onRetry={() => setOffline(null)}
                onClose={hasConn ? () => setTab('sessions') : undefined}
              />
            )}
            {shellView === 'incompatible' && sessionConn && compat && (
              <IncompatibleScreen compat={compat} conn={sessionConn} />
            )}
            {/* The list's toggle stands on the pane's leading edge — in the empty pane's
                band, then in the session header's — never in the app bar beside the mark. */}
            {canSplit && shellView === 'sessions' && (
              <EmptyPane navigation={navigation} />
            )}
            {panes.map((entry) => (
              <SessionPane
                key={entry.key}
                className={canSplit ? DESK_PANE_CLASS : PHONE_PANE_CLASS}
                isHeld={entry.isTop && !canSplit && shellView === 'sessions'}
                isBackground={!entry.isTop}
              >
                {entry.target && client && subscriptions && (
                  <SessionActive.Provider value={entry.isTop}>
                    <CommandScope isOn={entry.isTop}>
                      <SessionEventsContext.Provider value={subscriptions}>
                        <SessionScreen
                          client={client}
                          subscriptions={subscriptions}
                          sid={entry.target.sid}
                          navigation={navigation}
                          searchTarget={entry.isTop && searchLanding?.pane === entry.key ? searchLanding.hit : undefined}
                          fresh={freshKeys.has(entry.key)}
                          talk={entry.isTop ? entry.target.talk : undefined}
                          onBack={entry.isTop ? leaveSession : ignoreBack}
                          onOpenSession={(sid, fresh) =>
                            void openGatewaySession(entry.target!.conn, sid, fresh, undefined, entry.target!.sid)
                          }
                          onParent={reportParent}
                          onOpenParent={(sid) => returnToSession(entry.target!.conn, sid)}
                          onManageProviders={openProviderSettings}
                        />
                      </SessionEventsContext.Provider>
                    </CommandScope>
                  </SessionActive.Provider>
                )}
              </SessionPane>
            ))}
          </main>
          {canSplit && client && sessionConn && (
            <UsageBar
              key={JSON.stringify([client.base, visibleSid])}
              client={client}
              sessionId={visibleSid}
              onManage={(providerId) => setSettingsDestination({ providerMachineUrl: sessionConn.url, providerId })}
            />
          )}

          {settingsDestination && (
            <SettingsDialog
              gateways={conns}
              primaryUrl={primary?.url}
              providerMachineUrl={settingsDestination.providerMachineUrl}
              providerId={settingsDestination.providerId}
              machineUrl={settingsDestination.machineUrl}
              contextSession={openTarget ? { url: openTarget.conn.url, sid: openTarget.sid } : undefined}
              onAddMachine={addConnection}
              onMakePrimary={async (conn) => {
                await Promise.all([setPrimaryUrl(conn.url), setActiveUrl(conn.url)]);
                setPrimary(conn);
                setActive(conn);
                setOpenTarget(null);
                setOffline(null);
                setTab('sessions');
              }}
              onRename={async (conn, label) => {
                const updated = { ...conn, label };
                await upsertConnection(updated);
                await refresh();
              }}
              onRemove={async (conn) => {
                await removeConnection(conn.url);
                await refresh();
              }}
              onSelectAddress={selectMachineAddress}
              onClose={() => setSettingsDestination(null)}
            />
          )}
          {client && (
            <GlobalApps
              client={client}
              hub={subscriptions}
              apps={globalApps}
              openId={globalAppId}
              onClose={closeGlobalApp}
            />
          )}
          {scopedSettings && (
            <ScopedSettingsScreen
              client={scopedSettings.client}
              target={scopedSettings.target}
              onClose={() => setScopedSettings(null)}
            />
          )}
        </Shell>
      </OpenScopedSettings.Provider>
    </OpenMachineSettings.Provider>
    </CommandProvider>
  );
}

interface ShellCommandsProps {
  handlers: CommandHandlers;
}

/** Registers the shell's verbs inside the provider that the shell itself renders. */
function ShellCommands({ handlers }: ShellCommandsProps) {
  useCommands(handlers);
  return null;
}

interface HeaderProps {
  /** Open the search dialog. `null` while there is no session list to search. */
  onSearch: (() => void) | null;
  /** The listed global apps: one icon button each, which opens that app. */
  globalApps?: { apps: readonly LiveView[]; openId: string | null; onOpen: (view: LiveView) => void };
}

/**
 * The app's name at the top of the sidebar, as Codex names itself there. Its chevron opens
 * the app's own menu; the glass beside it opens the search.
 */
function AppNameRow({ onSettings, onMachines, onSearch }: {
  onSettings: () => void;
  onMachines: () => void;
  onSearch: (() => void) | null;
}) {
  const name = useBrand().name ?? VIS_NAME;
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const trigger = useRef<HTMLButtonElement>(null);
  const openMenu = () => {
    if (trigger.current) setMenu(menuPosition(trigger.current.getBoundingClientRect(), MENU_WIDTH));
  };
  return (
    <div data-app-name className="flex min-h-11 items-center gap-2 pr-2 pl-4 mouse:min-h-9 mouse:pr-1.5">
      <button
        ref={trigger}
        type="button"
        aria-label={`${name} menu`}
        aria-haspopup="dialog"
        aria-expanded={menu !== null}
        onClick={openMenu}
        className="flex min-w-0 items-center gap-1.5 text-head font-semibold text-white outline-none focus-visible:ring-1 focus-visible:ring-accent"
      >
        <span className="truncate">{name}</span>
        <ChevronIcon open className="size-3.5 shrink-0 text-dialog-hint" />
      </button>
      <Button
        size="icon"
        variant="ghost"
        type="button"
        className="ml-auto"
        aria-label="Search sessions"
        aria-keyshortcuts="/"
        title="Search sessions (/ or Cmd+F)"
        disabled={!onSearch}
        onClick={() => onSearch?.()}
      >
        <SearchIcon className="size-4" />
      </Button>
      {menu && (
        <DropdownMenu open onOpenChange={() => setMenu(null)}>
          <DropdownMenuContent label={`${name} menu`} at={menu}>
            <DropdownMenuItem
              title="Preferences"
              icon={<SettingsIcon className="size-3.5" />}
              onSelect={() => {
                setMenu(null);
                onSettings();
              }}
            />
            <DropdownMenuItem
              title="Machines"
              onSelect={() => {
                setMenu(null);
                onMachines();
              }}
            />
          </DropdownMenuContent>
        </DropdownMenu>
      )}
    </div>
  );
}

function SessionActions({ onAppSettings }: { onAppSettings: () => void }) {
  return (
    <>
      <Button
        size="icon"
        variant="ghost"
        type="button"
        aria-label="Open preferences"
        title="Preferences"
        onClick={onAppSettings}
      >
        <SettingsIcon className="size-4" />
      </Button>
    </>
  );
}

export function Header({ onSearch, globalApps }: HeaderProps) {
  // `/` opens the search from anywhere on the shell except a field, where it is a
  // character someone is typing. From a field, C-x s s opens it, as in the TUI
  // (`CommandSurface`). A chord with a modifier is never this key. Another dialog
  // keeps the keyboard while it holds focus, and a key something inside already
  // handled stays its own. The search dialog it opens owns Escape.
  useEffect(() => {
    if (!onSearch) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== '/' || event.metaKey || event.altKey || event.ctrlKey || event.defaultPrevented) return;
      const at = document.activeElement as HTMLElement | null;
      if (at?.closest('[role="dialog"]')) return;
      const isField =
        !!at &&
        (at.isContentEditable ||
          at.tagName === 'INPUT' ||
          at.tagName === 'TEXTAREA' ||
          at.tagName === 'SELECT');
      if (isField) return;
      event.preventDefault();
      onSearch();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [onSearch]);
  // Reserve the iPhone island inside the header background so every action sits
  // below it. iPad has no island; browsers keep their visible status-bar inset.
  const nativeIos = isIosNativeApp();
  const brand = useBrand();
  const name = brand.name ?? VIS_NAME;
  const mark = (brand.logo || brand.name) && (
    <>
      {brand.logo && <BrandLogo className="h-8 w-auto max-w-32 object-contain" />}
      {brand.name && (
        <span className="truncate font-mono text-head font-extrabold tracking-[0.14em] text-white">
          {brand.name}
        </span>
      )}
    </>
  );
  const inset = `shrink-0 pt-[env(safe-area-inset-top)] ${nativeIos ? 'sm:pt-0' : ''}`;
  if (!mark && !globalApps?.apps.length && !brand.links?.length) {
    return <div aria-hidden="true" className={inset} />;
  }
  return (
    // On the macOS desktop the bar is also the title bar: its empty parts drag the window.
    <header
      data-app-header
      data-tauri-drag-region
      className={`relative z-30 border-b border-edge-strong bg-panel-2 ${inset}`}
    >
      <div
        data-tauri-drag-region
        className="flex w-full items-center gap-3 pl-[max(1rem,env(safe-area-inset-left))] pr-[max(1rem,env(safe-area-inset-right))] titlebar:pl-24"
      >
        {/* `data-wordmark` places the memory overlay's dot just after the wordmark. */}
        {mark && (brand.href ? (
          <a
            href={brand.href}
            target="_blank"
            rel="noopener noreferrer"
            className="flex h-12 min-w-0 items-center gap-2.5"
            aria-label={name}
            data-wordmark
          >
            {mark}
          </a>
        ) : (
          <div
            className="flex h-12 min-w-0 items-center gap-2.5 titlebar:*:pointer-events-none"
            aria-label={name}
            data-wordmark
            data-tauri-drag-region
          >
            {mark}
          </div>
        ))}
        {/* Global destinations share the same labelled icon controls. The negative margin
            takes back the empty face beside the last 16px glyph, so it ends on the bar's
            inset exactly as the mark starts on it. */}
        <div data-tauri-drag-region className="-mr-2 ml-auto flex h-12 items-center gap-2 mouse:-mr-1.5">
          {/* The icon links of a white label. A phone has no room for them beside the mark. */}
          {brand.links && brand.links.length > 0 && (
            <div className="hidden items-center gap-2 sm:flex">
              {brand.links.map((link) => (
                <Button key={`${link.label} ${link.href}`} asChild variant="external-link">
                  <a href={link.href} target="_blank" rel="noopener noreferrer" aria-label={link.label} title={link.label}>
                    <AppIcon name={appIconName(link.icon)} className="size-4" />
                  </a>
                </Button>
              ))}
            </div>
          )}
          {/* Each global app has its own icon here, so it opens with one tap. */}
          {globalApps?.apps.map((view) => (
            <Button
              size="icon"
              key={view.id}
              type="button"
              aria-label={`Open ${view.title}`}
              title={view.title}
              variant={globalApps.openId === view.id ? 'default' : 'ghost'}
              aria-haspopup="dialog"
              aria-expanded={globalApps.openId === view.id}
              disabled={!canOpenApp(view)}
              onClick={() => globalApps.onOpen(view)}
            >
              <AppIcon name={view.icon} className="size-4" />
            </Button>
          ))}
        </div>
      </div>
    </header>
  );
}

function Splash() {
  const name = useBrand().name ?? VIS_NAME;
  return (
    <div className="flex h-full items-center justify-center bg-ink" aria-label={`Loading ${name}`}>
      <BrandLogo alt={name} className="h-16 w-auto animate-pulse object-contain" />
    </div>
  );
}

interface ShellProps {
  children: ReactNode;
}

export function Shell({ children }: ShellProps) {
  // Keep the shell in the page's layout layer: absolute positioning avoids the
  // lagging fixed WebKit layer during rotation. The viewport hook mutates only
  // this root's geometry synchronously, without a React render between focus
  // and the composer moving above the keyboard.
  const shellRef = useRef<HTMLDivElement>(null);
  useVisualViewportShell(shellRef);
  return (
    <div
      ref={shellRef}
      data-viewport-shell
      className="isolate absolute inset-0 flex h-full min-h-0 flex-col overflow-hidden bg-ink text-body"
    >
      {children}
    </div>
  );
}
