import { type Dictation } from '../lib/dictation';
import { useCallback, useEffect, useEffectEvent, useMemo, useRef, useState } from 'react';
import type { GatewayConn } from '../lib/types';
import type { PluginTarget } from '../lib/open-settings';
import type { SettingLevel } from '../lib/wire.generated';
import { nextOpenTarget, type OpenTarget } from '../lib/open-session';
import { GatewayClient } from '../lib/gateway';
import { normalizeBase } from '../lib/gateway-base';
import { PEOPLE_SETTINGS_HASH } from '../lib/identity-link';
import type { TranscriptHit } from '../lib/transcript-hit';
import {
  forgetOpenSession,
  getPrimaryConnection,
  loadConnections,
  loadOpenSession,
  rememberOpenSession,
} from '../lib/storage';
import type { OpenSession } from '../lib/storage';
import { mergeAddresses, normalizeAddress } from '../lib/endpoints';
import { machineOutage } from '../lib/fleet-outage';
import { onAway } from '../lib/wake';
import { parsePairing } from '../lib/pairing';
import { onPairingLink } from '../lib/deeplink';
import {
  hydratePendingShare,
  parseShareLink,
  onSharedText,
  receiveSharedText,
  peekUnclaimedShare,
  claimPendingShare,
  dropPendingShare,
  type SharedPayload,
} from '../lib/share-intake';
import { discardSharedFiles } from '../lib/share-files';
import { type WebLaunch } from '../lib/web-launch';
import { projectPath } from '../lib/fleet';
import { randomUuid } from '../lib/uuid';
import { useSharedSpaces } from '../lib/use-shared-spaces';
import { isSessionEntered, parseRoute, parseSessionDeepLink, screenKey, sessionHash } from '../lib/router';
import { requestMcpAppOpen } from '../lib/mcp-app';
import { parseTalkLink, talkConnection, type TalkLink } from '../lib/talk';
import { reclaimViewportForExternalNavigation } from '../lib/viewport';
import { dismissTopLayer } from '../lib/edge-back';
import { App as CapacitorApp } from '@capacitor/app';
import { onPushTap } from '../lib/push';
import { useSidebar } from '../lib/sidebar';
import { pushIntentFrom, resolvePushIntent, type PushIntent } from '../lib/push-intent';
import { useAppGateways, useSessionGateway, type AppGateways } from './useAppGateways';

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

/** The pane of session `sid` on `conn`: one key for each session screen. */
export const paneKey = (conn: GatewayConn, sid: string) => `${conn.url}:${sid}`;

function sessionRoot(origin: Parameters<typeof projectPath>[0]) {
  return projectPath(origin) || undefined;
}

function useAppSettings(openTarget: OpenTarget | null) {
  const [settingsDestination, setSettingsDestination] = useState<{
    machines?: boolean;
    browser?: boolean;
    plugins?: boolean;
    people?: boolean;
    providerMachineUrl?: string;
    /** The provider row that machine settings focus, from a Sign in button (#406). */
    providerId?: string;
    machineUrl?: string;
  } | null>(null);
  const applySettingsRoute = useCallback((hash: string) => {
    setSettingsDestination(current => hash === PEOPLE_SETTINGS_HASH ? { people: true } : current?.people ? null : current);
  }, []);
  // Settings of one project, group or session that another settings dialog opened (#373).
  const [scopedSettings, setScopedSettings] = useState<{
    client: GatewayClient;
    target: SettingLevel;
  } | null>(null);
  // The app cog opens the fleet. The model picker already knows which machine owns
  // its providers, so its cog opens that machine instead of asking the question again.
  // A provider's own Sign in button also names that provider, so its row is focused (#406).
  const openSettings = useCallback(() => setSettingsDestination({}), []);
  const session = useRef<PluginTarget | null>(null);
  const plugins = useMemo(() => ({
    session,
    manage: () => setSettingsDestination({ plugins: true }),
    bind(target: PluginTarget) {
      session.current = target;
      return () => { if (session.current === target) session.current = null; };
    },
  }), []);
  const openBrowserSettings = useCallback(() => setSettingsDestination({ browser: true }), []);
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
  const openScopedSettings = useCallback((scopedClient: GatewayClient, target: SettingLevel) => {
    setSettingsDestination(null);
    setScopedSettings({ client: scopedClient, target });
  }, []);
  return {
    settingsDestination, setSettingsDestination, scopedSettings, setScopedSettings,
    openSettings, openBrowserSettings, plugins, openMachineSettings, openProviderSettings, openScopedSettings, applySettingsRoute,
  };
}

type AppSettings = ReturnType<typeof useAppSettings>;
type SetTarget = React.Dispatch<React.SetStateAction<OpenTarget | null>>;

function useSessionHistory(
  { conns, setActive }: AppGateways,
  openTarget: OpenTarget | null,
  setOpenTarget: SetTarget,
  closeOverlays: () => void,
) {
  // The tap must paint the session on the frame it happens on. Remembering the
  // active gateway and the watch list are Capacitor Preferences writes — bridge
  // round trips — and awaiting them BEFORE the state flip is exactly the lag
  // between tapping a row and seeing the transcript. Nothing on this path reads
  // them back, so they are persisted underneath the navigation, not in front of
  // it.
  const activateSession = useCallback(
    (conn: GatewayConn, sid: string, fresh = false, talk?: string, from?: string) => {
      if (isSessionEntered(screenKey(openTarget), screenKey({ conn, sid }))) closeOverlays();
      setActive(conn);
      setOpenTarget((current) => nextOpenTarget(current, { conn, sid, fresh, talk, from }));
      void rememberOpenSession(conn.url, sid).catch(() => undefined);
    },
    [setActive, setOpenTarget, openTarget, closeOverlays],
  );

  // Session switches replace the browser URL. Keep a separate cursor so browser
  // Back still leaves the transcript, and never store credentials in the trail.
  type Visit = Pick<GatewayConn, 'url' | 'id'> & { sid: string; from?: string };
  const [trail, setTrail] = useState<{ visits: Visit[]; index: number }>({ visits: [], index: -1 });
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
  function returnToSession(conn: GatewayConn, sid: string) {
    if (previousSession?.url === conn.url && previousSession.sid === sid) previousSession.open();
    else openGatewaySession(conn, sid);
  }
  return { previousSession, nextSession, returnToSession, openGatewaySession };
}

type OpenSessionOnGateway = ReturnType<typeof useSessionHistory>['openGatewaySession'];

function useHashRoute(
  { conns, active, ready }: AppGateways,
  openTarget: OpenTarget | null,
  setOpenTarget: SetTarget,
  openGatewaySession: OpenSessionOnGateway,
  spaceId: string | null,
  openSpace: (id: string) => void,
  fromShare: boolean,
  peopleSettingsOpen: boolean,
  applySettingsRoute: (hash: string) => void,
) {
  const [routeApplied, setRouteApplied] = useState(false);
  // Hash routing: a session is a shareable URL (#/s/<sid>?gw=<gateway-url>).
  // Apply the current hash to view state, and follow browser back/forward and
  // pasted links via `hashchange`. Opening still needs the gateway paired
  // locally (its bearer token is never in the link).
  const applyRoute = useCallback(
    (hash: string) => {
      applySettingsRoute(hash);
      const route = parseRoute(hash);
      if (route.name === 'space') return openSpace(route.id);
      if (route.name === 'session') {
        if (route.app) requestMcpAppOpen(route.sid, route.app);
        const conn = (route.gw && conns.find((c) => c.id === route.gw)) || active;
        if (conn) {
          void openGatewaySession(conn, route.sid);
          return;
        }
      }
      setOpenTarget(null);
    },
    [conns, active, openGatewaySession, openSpace, setOpenTarget, applySettingsRoute],
  );

  // Apply the initial hash once connections are loaded, then track hashchange.
  // True only while a history entry WE pushed (the list → session step) is on
  // top of the stack. Nothing else may be popped: a session reached by deep link
  // or cold start has no entry of ours beneath it, and going back from there
  // would leave the app.
  const pushedSessionRef = useRef(false);
  useEffect(() => {
    if (!ready) return;
    let pending = !routeApplied;
    if (pending) {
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
      const resume = !hash && active ? loadOpenSession().catch(() => null) : Promise.resolve(null);
      void resume.then((open) => {
        if (!pending) return;
        const conn = open && resumableConnection(open, conns);
        if (open && conn) openGatewaySession(conn, open.sid);
        else applyRoute(hash);
        pending = false;
        setRouteApplied(true);
      });
    }
    const onHash = () => {
      if (pending) {
        pending = false;
        setRouteApplied(true);
      }
      // Back from a shared file may land on a session we pushed over the list.
      pushedSessionRef.current = history.state?.visSession === true;
      applyRoute(window.location.hash);
    };
    window.addEventListener('hashchange', onHash);
    return () => {
      pending = false;
      window.removeEventListener('hashchange', onHash);
    };
  }, [ready, routeApplied, applyRoute, active, conns, openGatewaySession]);

  // Reflect view state back into the URL so the address bar is always shareable.
  useEffect(() => {
    if (!ready || !routeApplied) return;
    // Prefer the freshest captured gateway id (backfilled after open) over the
    // one snapshotted into openTarget, so the shareable URL cleans up in place.
    const gwId = conns.find((c) => c.url === openTarget?.conn.url)?.id ?? openTarget?.conn.id;
    const desired = openTarget
      ? sessionHash(openTarget.sid, gwId)
      : spaceId ? `#/space/${spaceId}` : peopleSettingsOpen ? PEOPLE_SETTINGS_HASH : '#/';
    const current = window.location.hash || '#/';
    if (current === desired) return;
    // Opening a session is this app's ONE forward navigation, so it is the one
    // that earns a history entry. Rewriting every route in place left the stack
    // empty, which is why Android's back gesture quit the app from inside a
    // session instead of returning to the list. Everything else — tab switches,
    // the gateway id backfilled into an already-open session — still rewrites
    // the current entry, so back never walks through cosmetic URL repairs.
    // A sent attachment opens its destination over the source session.
    const source = parseRoute(current).name;
    const isOpening = (!!(openTarget || spaceId) && source === 'sessions') || (fromShare && source === 'session');
    try {
      if (isOpening) history.pushState({ visSession: true }, '', desired);
      else history.replaceState(pushedSessionRef.current ? { visSession: true } : null, '', desired);
    } catch {
      // WebKit throws after 100 changes in 10 s. The session opens without its address.
      return;
    }
    if (isOpening) pushedSessionRef.current = true;
  }, [openTarget, spaceId, ready, routeApplied, conns, fromShare, peopleSettingsOpen]);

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
  }, [setOpenTarget]);
  return { routeApplied, leaveSession };
}

function useSessionParent(openTarget: OpenTarget | null, client: GatewayClient | null) {
  const visibleSid = openTarget?.sid;
  // System Back opens the parent reported by the session, or the list.
  const [parents, setParents] = useState<Readonly<Record<string, string | null>>>({});
  const reportParent = useCallback((sid: string, parentId: string | null) => {
    setParents((known) => (known[sid] === parentId ? known : { ...known, [sid]: parentId }));
  }, []);
  // Use the opener while the gateway has no snapshot of the session yet.
  const cachedSession = useMemo(
    () => visibleSid ? client?.cachedSession?.(visibleSid) : null,
    [client, visibleSid],
  );
  const cachedParent = cachedSession?.agent?.role === 'subagent' ? cachedSession.agent.parent_id : null;
  const parentSid = openTarget && openTarget.sid in parents
    ? parents[openTarget.sid]
    : (cachedSession ? cachedParent : openTarget?.from) ?? null;
  return { parentSid, reportParent };
}

function useSessionKeys(openTarget: OpenTarget | null, dictation: Dictation | null) {
  // Keep the parent mounted on phones so returning preserves its scroll position.
  const openKey = openTarget ? paneKey(openTarget.conn, openTarget.sid) : null;
  const [freshKeys, setFreshKeys] = useState<ReadonlySet<string>>(() => new Set());
  if (openTarget?.fresh && openKey && !freshKeys.has(openKey)) setFreshKeys(new Set(freshKeys).add(openKey));
  if (!openTarget && !dictation && freshKeys.size > 0) setFreshKeys(new Set());
  const [lastPaneKey, setLastPaneKey] = useState<string | null>(null);
  if (openKey && openKey !== lastPaneKey) setLastPaneKey(openKey);
  return { openKey, freshKeys, lastPaneKey };
}

export function useAppNavigation(launch: WebLaunch | null, dictation: Dictation | null) {
  const gateways = useAppGateways(launch);
  const [openTarget, setSession] = useState<OpenTarget | null>(null);
  const [space, setSpace] = useState<{ id: string; through?: number } | null>(null);
  const spaceId = space?.id ?? null;
  const setOpenTarget = useCallback<SetTarget>(target => {
    setSpace(null);
    setSession(target);
  }, []);
  const gateway = useSessionGateway(gateways.active, openTarget);
  const { client } = gateway;
  const settings = useAppSettings(openTarget);
  const { settingsDestination, setSettingsDestination } = settings;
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
  const [searchLanding, setSearchLanding] = useState<{ pane: string; hit: TranscriptHit }>();
  const [isSidebarShown, toggleSidebar, revealChooser] = useSidebar(
    openTarget ? paneKey(openTarget.conn, openTarget.sid) : undefined,
  );
  // Stable, so a render of the shell that leaves the list alone skips it (`SessionsList`).
  const startSearch = useCallback(() => setSearching(true), []);
  // A guest has no search. It opens when one gateway belongs to this person.
  const canSearch = useMemo(
    () => gateways.conns.length === 0 || gateways.conns.some((conn) => !new GatewayClient(conn).isMember),
    [gateways.conns],
  );
  const openSearch = canSearch ? startSearch : null;
  // Dismiss overlays on entry, including async creation and external links.
  // Leaving a session must keep the machine settings that initiated the change.
  const closeOverlays = useCallback(() => {
    closeSearch();
    setSettingsDestination(null);
  }, [closeSearch, setSettingsDestination]);
  const history = useSessionHistory(gateways, openTarget, setOpenTarget, closeOverlays);
  const { openGatewaySession, returnToSession } = history;
  // The pencil beside the arrows: a new session in the open session's project.
  const [newHere, setNewHere] = useState<{ isBusy: boolean; error: string | null }>({ isBusy: false, error: null });
  // Opening a session from the LIST is the moment a parked share gets its
  // destination: every door out of that screen — a row, a fresh session, a fork —
  // arrives here. Claiming first is what lets the composer that mounts next take
  // the payload, and what stops the session that merely happened to be open from
  // taking it before the human chose.
  const openSharedTarget = useCallback(
    (conn: GatewayConn, sid: string, fresh = false, hit?: TranscriptHit) => {
      setSearchLanding(hit ? { pane: paneKey(conn, sid), hit } : undefined);
      claimPendingShare({ gateway: normalizeBase(conn.url), sid });
      closeSearch();
      openGatewaySession(conn, sid, fresh);
    },
    [closeSearch, openGatewaySession],
  );
  /** Start a session in the open session's project and open it, as `/new-session` does. */
  async function startNewHere() {
    if (!client || !openTarget || newHere.isBusy) return;
    const { conn, sid } = openTarget;
    setNewHere({ isBusy: true, error: null });
    try {
      const origin = await client.session(sid);
      const created = await client.createSession({
        root: sessionRoot(origin),
        projectId: origin.project_id,
        idempotencyKey: `companion:${randomUuid()}`,
      });
      setNewHere({ isBusy: false, error: null });
      if (created.id) openSharedTarget(conn, created.id, true);
    } catch (cause) {
      setNewHere({ isBusy: false, error: (cause as Error).message });
    }
  }
  const screen = screenKey(openTarget);
  const shownScreen = useRef(screen);
  useEffect(() => {
    const previous = shownScreen.current;
    shownScreen.current = screen;
    // Going back to the list is the moment a cold start stops owing the
    // transcript: only an app that DIED with one open reopens it.
    if (previous && !screen) void forgetOpenSession().catch(() => undefined);
  }, [screen]);

  // The pointer measures absence, not reading time: re-stamp it as the app goes
  // to the background, so a relaunch minutes after iOS discarded the WebContent
  // process reopens the transcript that was on screen, however long it was read.
  useEffect(() => {
    if (!openTarget) return;
    const { conn, sid } = openTarget;
    return onAway(() => void rememberOpenSession(conn.url, sid).catch(() => undefined));
  }, [openTarget]);

  const openSpace = useCallback((id: string, through?: number) => {
    closeOverlays();
    setSession(null);
    setSpace({ id, through });
  }, [closeOverlays]);
  const { routeApplied, leaveSession } = useHashRoute(
    gateways, openTarget, setOpenTarget, openGatewaySession, spaceId, openSpace, space?.through !== undefined,
    settingsDestination?.people === true, settings.applySettingsRoute,
  );
  const { active, primary, conns, setOffline, setActive, addConnection } = gateways;
  // The share still owed a session. The SHELL holds it because the list is the
  // chooser: until a composer takes it, every screen that could receive it has
  // to be able to say what is waiting.
  const [pendingShare, setPendingShare] = useState<SharedPayload | null>(peekUnclaimedShare);
  // A share sheet drop, an Android `ACTION_SEND`, or a Shortcuts run carries a
  // payload but NO destination — and only the human knows which conversation a
  // voice memo belongs to. So a share opens the LIST, never a session: the
  // fleet list already names every session on every machine, and the yellow +
  // on a project header is the "new session" answer. The payload stays parked
  // until a composer takes it, so choosing slowly never loses it.
  const shareWaiting = useRef(false);
  const openSharedSession = useEffectEvent(async () => {
    shareWaiting.current = !routeApplied;
    if (!routeApplied || !peekUnclaimedShare()) return;
    closeOverlays();
    setOpenTarget(null);
    setOffline(null);
    revealChooser();
    const conn = active ?? (await getPrimaryConnection());
    if (!conn) return;
    setActive(conn);
  });

  // Dropping the share: the staged copies go with it, or a shared memo stays on
  // the device as megabytes nobody asked us to keep.
  const discardShare = useCallback(() => {
    const share = dropPendingShare();
    if (share?.files?.length) void discardSharedFiles(share.files);
  }, []);

  // Every new payload opens the chooser, including a share from inside Vis.
  // Claimed shares no longer need the chooser. Only recent unclaimed shares
  // from storage steer a launch.
  useEffect(() => {
    let current = peekUnclaimedShare();
    let disposed = false;
    const off = onSharedText(() => {
      const share = peekUnclaimedShare();
      if (share && share !== current) void openSharedSession();
      current = share;
      setPendingShare(share);
    });
    void hydratePendingShare().then(() => {
      if (disposed) return;
      const share = peekUnclaimedShare();
      current = share;
      setPendingShare(share);
      if (share && Date.now() - (share.at ?? 0) < RESUMABLE_SHARE_MS) {
        void openSharedSession();
      }
    });
    return () => {
      disposed = true;
      off();
    };
  }, []);

  // Show the destination chooser after the initial route has been applied:
  // routing earlier would be overwritten by the hash we booted with.
  useEffect(() => {
    if (routeApplied && shareWaiting.current) void openSharedSession();
  }, [routeApplied]);

  // A Talk link waits here until the launch route is applied.
  const talkIntent = useRef<TalkLink | null>(null);
  // The Action Button (`Talk to Vis`): open the session of the link, or a new one,
  // and request hands-free voice there. Like a parked tap, it waits for the route.
  const routeTalk = useEffectEvent(() => {
    if (!talkIntent.current || !routeApplied || conns.length === 0) return;
    const link = talkIntent.current;
    talkIntent.current = null;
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
  });
  useEffect(() => {
    routeTalk();
  }, [routeApplied, conns, primary, active]);

  // Deep-linked pairing: vis://gateway?url=…&token=…
  // Deep-linked session: vis://s/<sid>?gw=<id> — the shareable form on native,
  // where the WebView origin (capacitor://localhost) is not an openable URL.
  // Shared drop: vis://share?url=…&text=…&title=… — the single shape the iOS
  // share extension, the Android SEND filter and the Shortcuts action all
  // rewrite whatever they were handed into.
  useEffect(() => {
    const subscription = onPairingLink(async (url) => {
      const parsed = parsePairing(url);
      if (parsed) {
        const connections = await loadConnections();
        const address = normalizeAddress(parsed.url);
        // Reopening a pairing link must not reconfigure an imported machine,
        // including one whose selected address has changed since the import.
        const addresses = connections.flatMap((conn) => [conn.url, ...(conn.alts ?? [])]);
        if (mergeAddresses(addresses).includes(address)) return;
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
        talkIntent.current = talk;
        routeTalk();
        return;
      }
      const hash = parseSessionDeepLink(url);
      // Route through the hash so a cold start and a warm resume take the same
      // path as a pasted web link (and browser back still works).
      if (hash) window.location.hash = hash;
    });
    return () => { void subscription.then((dispose) => dispose()); };
  }, [addConnection]);

  // A notification tap is a HANDOFF across a cold start, so it is PARKED, not
  // handled where it lands: Capacitor retains the tap until the first listener
  // consumes it, and that listener attaches on the first render — before the
  // saved machines are read back and before the launch route is applied. The
  // handler used to read the active gateway right there, find none, and return,
  // consuming the tap: the notification opened the app on the session list and
  // the session it was about never appeared. See `lib/push-intent.ts`.
  const pushIntent = useRef<PushIntent | null>(null);
  // Drain the parked tap as soon as the launch route is applied AND a gateway
  // exists to open it on — both of which arrive after the tap during a cold
  // start. Re-evaluated on every state change that could unblock it.
  const routePush = useEffectEvent(() => {
    if (!pushIntent.current) return;
    const outcome = resolvePushIntent(pushIntent.current, {
      isRouteApplied: routeApplied,
      conns,
      active,
      now: Date.now(),
    });
    if (outcome.action === 'wait') return;
    pushIntent.current = null;
    if (outcome.action === 'open') openGatewaySession(outcome.conn, outcome.sid);
  });
  useEffect(() => {
    routePush();
  }, [routeApplied, conns, active]);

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
      if (intent) {
        pushIntent.current = intent;
        routePush();
      }
    });
  }, []);

  const { parentSid, reportParent } = useSessionParent(openTarget, client);
  const keys = useSessionKeys(openTarget, dictation);
  function goBack() {
    if (openTarget && parentSid) returnToSession(openTarget.conn, parentSid);
    else leaveSession();
  }
  useSystemBack(settingsDestination, setSettingsDestination, !!(openTarget || spaceId), goBack);
  const chatConnection = useMemo(() => gateways.conns.find(conn => new GatewayClient(conn).isSignedIn), [gateways.conns]);
  const signedIn = !!chatConnection;
  const shortcuts = chatConnection && {
    load: (signal: AbortSignal) => new GatewayClient(chatConnection).shortcutSessions(signal),
    open: (sid: string) => { void history.openGatewaySession(chatConnection, sid); },
  };
  const { spaces: sharedSpaces, refresh: refreshSpaces, checking: checkingSpace, generation: spaceGeneration } = useSharedSpaces(signedIn, Boolean(spaceId));
  const sessions = {
    shortcuts, sharedSpaces, refreshSpaces, checkingSpace, spaceGeneration, signedIn, through: space?.through,
    ...history, ...keys, routeApplied, leaveSession, spaceId, openSpace, openTarget, setOpenTarget,
    pendingShare, discardShare, searchLanding, openSharedTarget, reportParent, parentSid,
    closeSearch, openSearch, query, setQuery, searching, isSidebarShown, toggleSidebar,
    newHere, startNewHere,
  };
  return { gateways, gateway, sessions, settings };
}

export type AppNavigation = ReturnType<typeof useAppNavigation>['sessions'];

function useSystemBack(
  settingsDestination: AppSettings['settingsDestination'],
  setSettingsDestination: AppSettings['setSettingsDestination'],
  inConversation: boolean,
  goBack: () => void,
) {
  const onBack = useEffectEvent(() => {
    // WHAT STANDS ON TOP GOES FIRST. An opened run, a document, the artifact sheet,
    // any dialog — that is the place the reader is IN, so back takes it down rather
    // than the session underneath it, exactly as a finger drawn in from its left
    // edge does. A layer says it is up while it is up (`lib/edge-back`).
    if (dismissTopLayer()) return;
    if (settingsDestination) {
      setSettingsDestination(null);
      return;
    }
    if (inConversation) {
      goBack();
      return;
    }
    try {
      void CapacitorApp.exitApp().catch(() => undefined);
    } catch {
      /* web build: nothing to exit */
    }
  });
  useEffect(() => onNativeBack(onBack), []);
}

/** Android replaces the browser's Back action as soon as the listener attaches. */
function onNativeBack(onBack: () => void) {
  let active = true;
  try {
    const listener = CapacitorApp.addListener('backButton', () => {
      if (active) onBack();
    }).catch(() => undefined);
    return () => {
      active = false;
      void listener.then((handle) => handle?.remove()).catch(() => undefined);
    };
  } catch {
    // The browser has no native plugin.
    return undefined;
  }
}
