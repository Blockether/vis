import type { SessionMatchHit, TranscriptSearchTarget } from '../lib/gateway';

import { searchTerms } from '../lib/search-highlight';
import { type ReactNode, useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { createPortal } from 'react-dom';
import { Alert } from '@/components/ui/alert';
import { LoadMore } from '@/components/ui/button';
import { overlayLayer } from '@/components/ui/layers';
import { Text } from '@/components/ui/text';
import { NoticeToast } from '../components/NoticeToast';
import { useSessionExport } from '../components/SessionExportMenu';
import { useSessionImport } from '../components/SessionImport';
import { useNotices } from '../lib/use-notices';
import {
  MachineGap,
  MachineProjectsButton,
  MachineSwitcher,
  MachineTab,
  NewSessionRow,
  SearchRow,
  ProjectsHeader,
  PullToSearchHint,
} from '../components/SessionNavigator';
import {
  NavigatorSkeleton,
  draftSearchText,
  type SessionListActions,
  type SessionRowAction,
  type SessionRowCommands,
} from '../components/SessionList';
import { SearchMessages } from '../components/SearchMessages';
import { OpenSessionHits } from '../components/OpenSessionHits';
import { SessionSearchDialog } from '../components/SessionSearchDialog';
import { SearchSessionRows, SessionSearchScopes, useSessionSearchScope, type SearchScope } from './sessions/SessionSearchScopes';
import {
  PinnedSessions,
  ProjectGroup,
  type PinnedRow,
  type ProjectActions,
  type ProjectPicking,
  type ProjectCreation,
  type ProjectGroupReading,
  type SessionRowsContext,
} from './sessions/SessionProjectGroups';
import { PANEL_SIZES } from '@/components/ui/menu-sizes';
import {
  GatewayClient,
  onTurnSending,
  onTurnSubmitted,
  type ProjectWindows,
  type SessionMatch,
} from '../lib/gateway';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import type { ForkPoint, GatewayConn, Session, SseEvent } from '../lib/types';
import { onWake } from '../lib/wake';
import { answeredTurnCount, unreadAfterVisit, unreadTurnCount } from '../lib/unread';
import { reassertBadge, syncBadge } from '../lib/badge';
import { notifyDesktopFleet } from '../lib/desktop-notify';
import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import {
  applyListScroll,
  forgetListScroll,
  parkedListScroll,
  rowOffset,
  topVisibleRow,
  useListScrollPark,
  type ListAnchor,
} from '../lib/list-scroll';
import { usePullToSearch, type PullPhase } from '../lib/pull-to-search';
import { keepWheelSpin } from '../lib/wheel-spin';
import { ProjectFolderSheet } from '../components/ProjectFolderSheet';
import { useDeskRail, useFitRows, useMouseDensity } from '../lib/fit-rows';
import {
  clearMachineOutage,
  isMachineHidden,
  machineOutage,
  rememberMachineOutage,
} from '../lib/fleet-outage';
import {
  draftMessageHasUnsent,
  draftMessageKey,
  sessionTitle,
  useDraftMessages,
} from '../lib/draft-messages';
import { shareSummary, type SharedPayload } from '../lib/share-intake';
import { favoriteRank, isFavorite, nextFavoriteRank } from '../lib/favorites';
import { useCommands } from '../lib/commands';
import {
  fleetError,
  fleetRead,
  machineCounts,
  machineLastActivity,
  machineKey,
  machineLabel,
  machineRead,
  projectGroups,
  projectPath,
  readSinceCounted,
  searchGroups,
  reconcileMachines,
  resolveScope,
  sameOverview,
  servedStopped,
  servedUnread,
  stoppedReadSinceCounted,
  scopedMachines,
  searchFanout,
  searchTally,
  sessionIsLive,
  sessionOrder,
  sessionIsArchived,
  sessionRowKey,
  machineProject,
  type FleetMachine,
  type ProjectGroupView,
} from '../lib/fleet';
import { createAttempt, creationKey } from './sessions/creation-key';

// The frames on the fleet feed: each one is the
// whole truth about one row — the status the next window read would have carried —
// so a list that already holds that row repaints it and reads nothing at all.
// `session.title_updated` arrives on both streams and is the same fact on either.
const FLEET_ROW_EVENTS = new Set(['session.status', 'session.title_updated']);

// A background poll issued right before the OS suspended the webview can never
// settle: it neither resolves nor rejects after the resume. A plain in-flight
// boolean would then stay latched forever and every later refresh would be
// skipped — the list froze until the app was restarted. Anything older than
// this is treated as lost.
const STALE_POLL_MS = 20_000;

// What the reachability poll costs while the fleet stream carries the news instead.
// It stays a net — a stream can stop without saying so — just a slack one, and a
// stream that drops puts the five-second cadence back on the very next tick.
const STREAMED_POLL_MS = 30_000;
const QUIET_POLL_MS = 30_000;
const WAKE_STREAM_WAIT_MS = 100;
// The fleet head does not report every edit on a deeper project page.
const PROJECT_PAGE_CHECK_MS = 60_000;

// Searching is a FLEET round trip — one ranked FTS query per paired machine, and on a
// large store the gateway spends ~130ms in SQLite before it answers. Firing that per
// keystroke would queue a search behind every letter of a word and leave the last one
// racing its own predecessors. This pause is what typing RESTING means: it gates the
// needle itself (`searchNeedle`), so it holds back the network AND every re-filter,
// re-rank and re-count the screen does — a keystroke costs the field alone.
const SEARCH_DEBOUNCE_MS = 200;

// Search has an interactive timeout shorter than the general transport budget, so one
// sleeping machine is reported rather than holding the whole fleet.
const SEARCH_REACH_MS = 8_000;

// How long the search pane's selection rests on a session before the pane reads its
// newest messages, so a held arrow key does not read every session that it passes.
const RECENT_DELAY_MS = 120;

// ONE machine's answer to the live question: the rows its search answered with, in the
// gateway's own order, where each of them matched, and whether the machine ANSWERED AT
// ALL. `reached: false` is not an empty result — it is the absence of one, and the
// screen prints it as such.
type SearchAnswer = {
  matches: SessionMatch[];
  rows: Session[];
  reached: boolean;
  total: number;
  nextCursor: string | null;
  paging?: boolean;
  pageError?: boolean;
};

// A machine that did not answer is not an empty result.
const UNREACHED: SearchAnswer = {
  matches: [], rows: [], reached: false, total: 0, nextCursor: null,
};

async function readSearchPage(
  api: GatewayClient,
  needle: string,
  signal: AbortSignal,
  filters: Parameters<GatewayClient['searchSessions']>[2],
) {
  const reach = new AbortController();
  const giveUp = () => reach.abort();
  signal.addEventListener('abort', giveUp, { once: true });
  if (signal.aborted) giveUp();
  const expiry = window.setTimeout(giveUp, SEARCH_REACH_MS);
  try {
    return await api.searchSessions(needle, reach.signal, filters).catch(() => null);
  } finally {
    window.clearTimeout(expiry);
    // Keep cancellation wired until this query and scope are replaced.
  }
}

// The fleet's answer to ONE needle, `''` being the recents. `asked` is who the question
// went to, so `asked.length - byMachine.size` is exactly how much of the search is still
// outstanding — the progress the screen reports while it waits.
type SearchAnswers = {
  needle: string | null;
  scopeKey: string;
  asked: string[];
  byMachine: Map<string, SearchAnswer>;
};

const NO_MACHINES: string[] = [];

// Nothing asked yet, so no needle is answered: not even the recents' blank one.
const NO_SEARCH: SearchAnswers = {
  needle: null,
  scopeKey: '',
  asked: NO_MACHINES,
  byMachine: new Map(),
};

// A RETRY IS A GESTURE, so it answers on a gesture's clock. The transport gives every
// request 30s (`REQUEST_TIMEOUT_MS`) and a list read can page, so a tile pressed on a
// machine that is blackholed rather than refused — a closed laptop does not refuse a
// socket — wore `Reconnecting…` for half a minute or more. Five seconds of silence IS
// the answer: the probe is cancelled and the tile says so.
const RETRY_TIMEOUT_MS = 5_000;

// The failure is a WORD, not a state: long enough to read, then gone. A verdict left
// standing turns into the strip's own furniture, and the next reader cannot tell it from
// something this machine is still saying.
const RETRY_NOTE_MS = 3_000;

// A SILENT PROBE HAS NOBODY WAITING ON IT, but it must not hold its machine's only
// reconnect slot open forever: a blackholed socket ends when somebody ends it, and the
// next poll is ten seconds away.
const RECONNECT_TIMEOUT_MS = 15_000;

// A MACHINE PAINTED FROM CACHE HAS NOT BEEN HEARD FROM. Its rows are paint, not proof,
// so its first read of the run is bounded: a closed laptop or a peer that dropped off
// the tailnet blackholes the socket rather than refusing it, and under the request
// deadline alone the cached rows stood behind a solid mark for half a minute while the
// machine was off. Nine seconds of silence is the verdict — the same patience the
// Machines screen gives a health probe — and it is recorded as this device's outage.
const COLD_PROBE_TIMEOUT_MS = 9_000;

// Each project PAGES its own history, a gateway-cut window at a time — so the DOM is
// bounded without a global window over the fleet.

// Same frames as the session transcript's spinner and the TUI's
// `paint-content-loading!` — one vocabulary for "working" across the product.
// Two placeholder projects with ragged title widths: an even grid reads as a
// rendered table, a ragged one reads as text that has not arrived yet.
const fleetClients = new Map<string, GatewayClient>();

function clientFor(conn: GatewayConn): GatewayClient {
  const key = `${conn.url}\u0000${conn.token ?? ''}`;
  const existing = fleetClients.get(key);
  if (existing) return existing;
  const client = new GatewayClient({ url: conn.url, token: conn.token });
  fleetClients.set(key, client);
  return client;
}

/** Read a session's transcript ahead of the click that is about to open it. */
// Keep the current list through one failed read of a machine that previously answered.
// The durable counter also hides its tab after three consecutive failures.
const OUTAGE_CONFIRMING_MISSES = 2;

// Reconcile paired machines with cached rows and remembered outage state.
function hydrateMachines(conns: GatewayConn[], previous: FleetMachine[]): FleetMachine[] {
  return reconcileMachines(conns, previous).map((machine) => {
    if (machine.error !== null) return machine;
    const key = machineKey(machine.conn);
    const outage = machineOutage(key);
    const isHidden = isMachineHidden(key);
    // Cached rows are paint data, not proof of current reachability.
    if (machine.sessions !== null)
      return outage ? { ...machine, error: outage, isRemembered: true, isHidden } : machine;
    const api = clientFor(machine.conn);
    // Seed machine-wide totals alongside cached rows.
    const overview = machine.overview ?? api.cachedProjectsOverview();
    const cached = api.cachedSessions();
    if (!cached && !outage) return overview ? { ...machine, overview } : machine;
    return {
      ...machine,
      sessions: cached ?? null,
      error: outage,
      isRemembered: outage !== null,
      isHidden,
      overview,
    };
  });
}

/**
 * Derive project page size from measured screen geometry. Touch retains useful row
 * density; pointer layouts keep a smaller emergency floor, and each layout reserves a
 * peek at the following project.
 */
const LIST_PEEK = 40;
const LIST_FOOT = 16;
const LIST_GEOMETRY = {
  // Outside the desk rail, numeric pages occupy their own line in the project band.
  touch: { row: 49, chrome: 211 + 44 + LIST_PEEK, min: 15 },
  mouse: { row: 33, chrome: 149 + 40 + LIST_FOOT + LIST_PEEK, min: 3 },
  // The wider desk rail shows row metadata, inline pages and its own 28px footer.
  desk: { row: 49, chrome: 149 + 28 + LIST_PEEK, min: 3 },
} as const;

/** Page size sent to the gateway for the current measured layout. */
function useSessionsPerPage(): number {
  const isMouse = useMouseDensity();
  const isDesk = useDeskRail();
  const geometry = isDesk
    ? LIST_GEOMETRY.desk
    : isMouse
      ? LIST_GEOMETRY.mouse
      : LIST_GEOMETRY.touch;
  return useFitRows(geometry);
}

/**
 * How wide the folder browser is placed from. The sheet is RIGHT-aligned to the
 * control it hangs from, so the anchor math needs the width before it has ever been
 * measured — which is exactly why the number and the class that paints it live
 * together in `PANEL_SIZES` rather than being restated here.
 */
const BROWSE_WIDTH = PANEL_SIZES.browse.width;

interface Props {
  /** Every paired machine, in pairing order. This screen renders the FLEET. */
  conns: GatewayConn[];
  /** The machine that leads and initially owns the sessions scope. */
  primary?: GatewayConn | null;
  /** The search the dialog asks. It is empty while the dialog is closed. */
  query: string;
  onQuery: (next: string) => void;
  subscriptions: SessionSubscriptionHub | null;
  /** No machine is answering at all — the shell decides what to show instead. */
  onUnreachable?: (message: string | null) => void;
  onOpen: (conn: GatewayConn, sid: string, fresh?: boolean, target?: TranscriptSearchTarget) => void | Promise<void>;
  /**
   * The session standing open in the pane beside this list, so the row it belongs to
   * can say so. `fresh` identifies a session this device just created, including a
   * fork made in the transcript rather than through the list. `null` while nothing
   * is open — and on a phone, where the transcript replaces the list.
   */
  openSession?: { conn: GatewayConn; sid: string; fresh?: boolean } | null;
  /**
   * Whether this screen is the one on the glass. It stays MOUNTED behind an open
   * transcript — its rows, scope, scroll position and expanded projects are the
   * reader's own frame — and everything below reads this to keep fleet-wide work
   * off a screen nobody can see.
   */
  isVisible: boolean;
  machineActions?: ReactNode;
  /**
   * Open the search dialog — the same door the app bar's glass is. It is `null`
   * while the dialog is ALREADY open, which stands the list's pull-down gesture
   * (`lib/pull-to-search`) down: a hint promising a dialog the reader is already
   * in is the screen lying to them.
   */
  onSearch: (() => void) | null;
  /** Whether the search dialog stands over the app. The list under it never filters. */
  isSearchOpen: boolean;
  /** Leave the search dialog. The shell clears the query with it. */
  onCloseSearch: () => void;
  /**
   * A share the OS handed over that no composer has taken yet. THIS LIST IS THE
   * CHOOSER — only the human knows whether a voice memo belongs to a session
   * that is already running or to a new one — so while a payload is parked the
   * list says what is waiting and every row is a destination.
   */
  share?: SharedPayload | null;
  /** Throw the parked share away, staged files included. */
  onDiscardShare?: () => void;
}

async function deleteOtherSessions(api: GatewayClient, ids: string[], gone: string[], kept: string[]) {
  for (const sid of ids) {
    try {
      await api.deleteSession(sid);
      gone.push(sid);
    } catch {
      kept.push(sid);
    }
  }
}

function hasGoodSnapshot(machine: FleetMachine | undefined) {
  return machine?.answered && machine.error === null;
}

function outageChanged(held: FleetMachine | undefined, failure: string, isHidden: boolean) {
  return held?.error !== failure || held.isRemembered || held.isHidden !== isHidden;
}

export function SessionsScreen({
  conns,
  primary = null,
  query,
  onQuery,
  subscriptions,
  onUnreachable,
  onOpen,
  openSession = null,
  isVisible,
  onSearch,
  machineActions,
  isSearchOpen,
  onCloseSearch,
  share = null,
  onDiscardShare,
}: Props) {
  const openSessionRef = useRef(openSession);
  useLayoutEffect(() => { openSessionRef.current = openSession; }, [openSession]);
  const primaryKey = primary ? machineKey(primary) : null;
  // A machine OWNS its projects: every row belongs to exactly one gateway, and a
  // project only exists inside the machine it lives on. The fleet is therefore
  // one entry per paired machine, seeded from that machine's last known list so
  // returning to this tab repaints the previous frame instantly; the effects
  // below revalidate each machine independently and reconcile on top.
  const [machines, setMachines] = useState<FleetMachine[]>(() => hydrateMachines(conns, []));
  // EVERY ACCEPTED SNAPSHOT OF A MACHINE, whether it moved anything or not. The gateway
  // owns the session groups and sends no fleet frame when one is renamed, so this list's
  // own read is the only thing that revalidates the wall of a project already on screen.
  const [machineReads, setMachineReads] = useState<ReadonlyMap<string, number>>(() => new Map());
  const [pageCheck, setPageCheck] = useState(0);
  // READS ASKED FOR ONE PROJECT, by machine and then by root: a session was created or forked
  // there. Only that project reads its page and wall again; the others keep theirs.
  const [projectNudges, setProjectNudges] = useState<
    ReadonlyMap<string, ReadonlyMap<string, number>>
  >(() => new Map());
  // A visit is local truth before the transcript's gateway read mark reaches this list.
  const [readFloors, setReadFloors] = useState<ReadonlyMap<string, number>>(() => new Map());
  const readFloorsRef = useRef(readFloors);
  // Exactly one paired machine is always active. The saved primary owns the first
  // scope; if it changes while this mounted screen is behind Settings, it becomes
  // the scope on return. Pressing the selected tab cannot turn it off.
  const [scopePick, setScopePick] = useState<string | null>(
    () => primaryKey ?? (conns[0] ? machineKey(conns[0]) : null),
  );
  useEffect(() => {
    if (primaryKey) setScopePick(primaryKey);
  }, [primaryKey]);
  const scope = resolveScope(machines, scopePick);

  // How far this run has got with the machines on screen. Everything below that has a
  // loading state reads this one value, and a machine's own tile and section read
  // `machineRead` of that machine; see `MachineRead` for the rule it states.
  const fleetState = fleetRead(machines, scope);
  // Keep raw field input separate from the settled search needle; filtering, ranking
  // and network work update only once typing pauses.
  const [searchNeedle, setSearchNeedle] = useState(() => query.trim());
  useEffect(() => {
    const next = query.trim();
    if (next === searchNeedle) return;
    // CLEARING IS NOT A SEARCH. An empty field asks no gateway anything, so the list
    // comes back on the same frame as the empty box instead of a pause later.
    if (!next) {
      setSearchNeedle('');
      return;
    }
    const timer = window.setTimeout(() => setSearchNeedle(next), SEARCH_DEBOUNCE_MS);
    return () => window.clearTimeout(timer);
  }, [query, searchNeedle]);
  // Every machine's answer to ONE question, filed under the needle it answered — a
  // fleet search is several round trips that land at different times, and the
  // screen has to be able to say which of them are still out. A machine answers
  // with its rows and where they matched in the same read.
  const [searchAnswers, setSearchAnswers] = useState<SearchAnswers>(NO_SEARCH);
  const searchControllerRef = useRef<AbortController | null>(null);
  const searchPagesRef = useRef(new Set<string>());
  // The create in flight and the project header that started it. Only that
  // header replaces its plus with the busy word.
  const [creating, setCreating] = useState<{
    at: string | null;
    label: string;
  } | null>(null);
  // A failed create belongs to its machine: removing that machine drops the message.
  const [createError, setCreateError] = useState<{ key: string; message: string } | null>(null);
  const [projectFolder, setProjectFolder] = useState<{
    conn: GatewayConn;
    at: MenuPosition;
    /** The project that moves; absent when the chosen folder becomes a new project. */
    project?: ProjectGroupView;
  } | null>(null);
  const pollStartedAt = useRef<number | null>(null);
  // Is the gateway pushing this list its fleet status, and when did the window last
  // cost a read? Refs, not state: the poll reads them on its own tick, and a cadence
  // must not re-run the effect that owns the timer.
  const fleetStreamingRef = useRef(false);
  const lastWindowReadAt = useRef(0);
  const headRound = useRef(0);
  const headCadence = useRef(new Map<string, { startedAt: number; round: number; unchanged: number }>());
  const activeScope = useRef(scope);
  useLayoutEffect(() => { activeScope.current = scope; }, [scope]);
  const wakeHeadFallback = useRef<number | undefined>(undefined);
  const lastReady = useRef<{ gateway: string; at: number } | null>(null);
  // Messages on their way, by gateway and session. Until the gateway answers, it
  // reads these rows idle, so every list read in that time keeps them live.
  const sendingRows = useRef(new Set<string>());
  // Only in-flight reads retain newer frames; settled snapshots need no overlay cache.
  // null parks a row until the post-terminal read has warmed its transcript.
  const fleetReads = useRef(
    new Set<{
      key: string;
      signal?: AbortSignal;
      startedAt: number;
      updates: Map<string, Partial<Session> | null>;
      superseded: boolean;
    }>(),
  );
  const gatewayRefreshes = useRef(new Set<string>());
  // The row action belongs to one session on one machine. Renaming edits its title
  // inline; deleting asks through `ConfirmRow` exactly where that session row stood.
  // Forking from the row copies the whole conversation; a turn cuts it in the transcript.
  const [rowAction, setRowAction] = useState<SessionRowAction | null>(null);
  const [actionBusy, setActionBusy] = useState(false);
  const [actionError, setActionError] = useState<string | null>(null);
  const listRef = useRef<HTMLDivElement>(null);
  const hintRef = useRef<HTMLDivElement>(null);
  // How far the finger has pulled the top of the list down, in the only three
  // steps the screen paints. It changes at most twice per gesture, never per frame.
  const [pullPhase, setPullPhase] = useState<PullPhase>('none');
  const refreshAnchorRef = useRef<ListAnchor | null>(null);
  // The create key of a new session whose request failed, by machine, project and group.
  // A retry reuses it, so a create that reached the gateway is not made twice.
  const createKeysRef = useRef(new Map<string, string>());
  // The reading position is put back at most once per mount, and never after the
  // reader has taken the scroller over.
  const restoredRef = useRef(false);
  const connsRef = useRef(conns);
  // The hub whose fleet stream is live. It carries ONE gateway, so the poll asks it which.
  const subscriptionsRef = useRef(subscriptions);
  const machinesRef = useRef(machines);
  // MACHINES THAT WENT SILENT ON A SEARCH. A ref, not state: nothing on screen reads it
  // (the answers already say who could not be reached) and a re-render for it would
  // restart the very effect that writes it.
  const searchSilentRef = useRef(new Set<string>());
  // Refs mirror the latest props for callbacks that must not re-subscribe on every
  // connection object identity change. Written in an effect so render stays pure.
  useEffect(() => {
    connsRef.current = conns;
    subscriptionsRef.current = subscriptions;
    machinesRef.current = machines;
  });
  // Transport identity of the WHOLE fleet: pairing, unpairing or re-tokening a
  // machine reloads it; renaming one never does.
  const fleetKey = conns.map((conn) => `${conn.url}\u0000${conn.token ?? ''}`).join('|');
  // Unsent words this device is holding, keyed by (gateway, session). An EMPTY
  // session that has some is DIRTY: it stays in the list — with a way back into
  // what you wrote, and a way to throw it away — instead of being hidden with
  // the words locked inside it.
  const draftMessages = useDraftMessages(isVisible);

  // The app icon's badge is the SAME tally as the dots on these rows: one per
  // answer this device has not read. It is written from here because this is
  // the only place that sees every machine at once — and said again on wake,
  // because `VisNotify` moved the number while the app was away and told
  // nobody. `syncBadge` also drops the delivered alerts of sessions that have
  // since been read, which is what keeps the extension's count honest.
  useEffect(() => {
    void syncBadge(machines);
  }, [machines]);
  useEffect(() => onWake(() => void reassertBadge()), []);

  // The desktop window receives no push at all, so it raises its own alerts from the fleet it is
  // already polling: a new answer or a new question while the app is open, and nothing on the
  // first pass, because opening the app is not news.
  useEffect(() => {
    void notifyDesktopFleet(machines);
  }, [machines]);

  // Anchor the top visible row around every asynchronous fleet mutation so staggered
  // machine responses cannot move content under the reader.
  const patchMachine = useCallback(
    (key: string, update: (machine: FleetMachine) => FleetMachine) => {
      refreshAnchorRef.current = topVisibleRow(listRef.current);
      setMachines((current) => {
        const index = current.findIndex((machine) => machineKey(machine.conn) === key);
        // Unpaired while its request was in flight: the answer is not fleet news.
        if (index < 0) return current;
        const next = update(current[index]);
        if (next === current[index]) return current;
        const copy = current.slice();
        copy[index] = next;
        return copy;
      });
    },
    [],
  );

  // Carry a visit through the list's slower reads, including an in-flight window.
  const noteOpenedRead = useCallback(
    (conn: GatewayConn, session: Session, seen = answeredTurnCount(session)) => {
      const rowKey = sessionRowKey(conn, session.id);
      if ((readFloorsRef.current.get(rowKey) ?? -1) >= seen) return;
      const next = new Map(readFloorsRef.current).set(rowKey, seen);
      readFloorsRef.current = next;
      setReadFloors(next);
      patchMachine(machineKey(conn), (machine) => {
        if (!machine.sessions) return machine;
        const previous = machine.sessions;
        const rows = machine.sessions.map((row) => {
          if (row.id !== session.id) return row;
          const unread = unreadAfterVisit(row, seen);
          return unread < unreadTurnCount(row)
            ? { ...row, is_unread: unread > 0, unread_answers: unread }
            : row;
        });
        return rows.some((row, index) => row !== previous[index])
          ? { ...machine, sessions: rows }
          : machine;
      });
    },
    [patchMachine],
  );
  // Row taps know their page's exact row; deep links use the best cached copy.
  useEffect(() => {
    if (!openSession) return;
    const { conn, sid } = openSession;
    const row =
      machinesRef.current.find((machine) => machineKey(machine.conn) === machineKey(conn))
        ?.sessions?.find((session) => session.id === sid) ?? clientFor(conn).cachedSession(sid);
    if (row) noteOpenedRead(conn, row);
  }, [openSession?.conn.url, openSession?.sid, noteOpenedRead]);

  // Closing the pane can follow another answer. Use the transcript's latest cached
  // read mark before the list is painted again; do not hide an unseen newer answer.
  const previouslyOpen = useRef(openSession);
  useLayoutEffect(() => {
    const prior = previouslyOpen.current;
    previouslyOpen.current = openSession;
    if (!prior) return;
    if (
      openSession &&
      sessionRowKey(prior.conn, prior.sid) === sessionRowKey(openSession.conn, openSession.sid)
    ) return;
    const cached = clientFor(prior.conn).cachedSession(prior.sid);
    if (cached)
      noteOpenedRead(prior.conn, cached, answeredTurnCount(cached) - unreadTurnCount(cached));
  }, [openSession, noteOpenedRead]);

  // ONE machine's list. Machines load independently on purpose: a gateway that is
  // asleep must not keep the machines next to it off the screen, and its failure
  // drops that machine out of the fleet view instead of taking the whole list down.
  //
  // It ANSWERS its failure as well as storing it: a retry the reader asked for has to
  // say what came back, in the tile that was pressed, and reading that off the state
  // this call is about to write would be reading it a paint too early.
  const loadMachine = useCallback(
    async (
      conn: GatewayConn,
      signal?: AbortSignal,
      deadlineMs?: number,
      // A QUIET READ adopts the window and the totals, but asks no project to read again.
      quiet = false,
    ): Promise<string | null> => {
      const key = machineKey(conn);
      const api = clientFor(conn);
      const updates = new Map<string, Partial<Session> | null>();
      for (const sending of sendingRows.current) {
        const [gateway, sid] = sending.split('\u0000');
        if (gateway === api.base) updates.set(sid, { live: true });
      }
      const startedAt = Date.now();
      const cadence = { startedAt, round: ++headRound.current, unchanged: headCadence.current.get(key)?.unchanged ?? 0 };
      headCadence.current.set(key, cadence);
      const flight = { key, signal, startedAt, updates, superseded: false };
      fleetReads.current.add(flight);
      // A BOUNDED READ FAILS ON ITS OWN DEADLINE. The outer signal is a cancellation —
      // the screen went away, nobody is owed an answer — and stays one. The deadline is
      // this read's own verdict: the machine did not speak, and the tile must say so.
      const probe = deadlineMs === undefined ? null : new AbortController();
      const cancel = () => probe?.abort();
      signal?.addEventListener('abort', cancel, { once: true });
      const giveUp =
        probe === null ? undefined : window.setTimeout(() => probe.abort(), deadlineMs);
      const silence =
        deadlineMs === undefined ? null : `silent for ${Math.round(deadlineMs / 1000)}s`;
      // ANY answer from this machine ends its darkness — both kinds. A gateway that was
      // merely busy when a search ran out of deadline must not stay skipped: the 10s poll
      // is what proves it alive again, and only a machine that keeps failing keeps being
      // passed over (see `searchFanout`). The same answer ends its OUTAGE: a machine is
      // back in `All` and back on the foreground load because it spoke, never because it
      // was asked.
      const alive = () => {
        searchSilentRef.current.delete(key);
        clearMachineOutage(key);
      };
      // Set insertion order is request order. A newer accepted snapshot supersedes
      // older reads of this machine, not a later read that is still in flight.
      const supersedeOlderReads = () => {
        for (const pending of fleetReads.current) {
          if (pending === flight) break;
          if (pending.key === key) pending.superseded = true;
        }
      };
      const requestSignal = probe?.signal ?? signal;
      const cancelled = () => signal?.aborted || flight.superseded;
      const failureMessage = (cause: unknown) =>
        probe?.signal.aborted && silence !== null ? silence : (cause as Error).message;
      const open = openSessionRef.current;
      const skipWarm = open && machineKey(open.conn) === key ? open.sid : undefined;
      return (async () => {
        try {
          // A poll that answers with the rows already on screen is NOT NEWS. Patching
          // anyway handed the list a new fleet array every ten seconds, and every memo
          // built from it — the scope filter, the sort, the project grouping, the pager
          // — re-ran under a reader who was only reading.
          const settle = (rows: Session[]) => {
            const held = machinesRef.current.find((machine) => machineKey(machine.conn) === key);
            const current = rows.flatMap((row) => {
              const update = updates.get(row.id);
              if (update === null) {
                const previous = held?.sessions?.find((session) => session.id === row.id);
                return previous ? [previous] : [];
              }
              const received = update ? { ...row, ...update } : row;
              const seen = readFloorsRef.current.get(sessionRowKey(conn, row.id));
              const unread = unreadAfterVisit(received, seen);
              const nextRow = unread < unreadTurnCount(received)
                ? { ...received, is_unread: unread > 0, unread_answers: unread }
                : received;
              return [nextRow];
            });
            const merged = reconcileSessions(held?.sessions ?? null, current);
            // The stable project totals arrive BESIDE the head window. Adopt both in one
            // patch so no intermediate frame tallies whichever session pages landed first.
            const reportedOverview = api.projectsOverview();
            const overview =
              reportedOverview && held?.overview && sameOverview(held.overview, reportedOverview)
                ? held.overview
                : reportedOverview;
            // Rows are muted above for visits made here, but the overview counted what the
            // gateway SERVED: that verdict travels beside the rows it no longer matches.
            const countedUnread = servedUnread(rows, held?.countedUnread);
            const countedStopped = servedStopped(rows, held?.countedStopped);
            if (!quiet) setMachineReads((current) => new Map(current).set(key, (current.get(key) ?? 0) + 1));
            const unchanged = held && held.error === null && held.answered &&
              merged === held.sessions && overview === held.overview &&
              countedUnread === held.countedUnread && countedStopped === held.countedStopped;
            cadence.unchanged = unchanged ? Math.min(cadence.unchanged + 1, 3) : 0;
            if (unchanged) return;
            patchMachine(key, (machine) => ({
              ...machine,
              sessions: merged,
              overview,
              countedUnread,
              countedStopped,
              error: null,
              answered: true,
              isRemembered: false,
              isHidden: false,
            }));
          };
          const next = await api.listSessions(requestSignal, skipWarm);
          if (cancelled()) return null;
          supersedeOlderReads();
          alive();
          settle(next);
          return null;
        } catch (cause) {
          if (cancelled()) return null;
          cadence.unchanged = 0;
          const failure = failureMessage(cause);
          const held = machinesRef.current.find((machine) => machineKey(machine.conn) === key);
          const misses = rememberMachineOutage(key, failure);
          // Keep a previously active list through one miss, but save every failed attempt.
          if (misses < OUTAGE_CONFIRMING_MISSES) {
            if (hasGoodSnapshot(held)) return failure;
          }
          const isHidden = isMachineHidden(key);
          // A FAILURE THAT SAYS NOTHING NEW IS NOT NEWS EITHER (same rule as `settle`).
          // Re-patching an unchanged verdict handed the list a new fleet array on every
          // poll — and with it a re-anchored scroll position and every memo built from the
          // fleet — for a machine that has not been on screen since it went dark.
          // A REMEMBERED failure is not this same verdict: this read is what CONFIRMS the
          // darkness in THIS run, and the shell's offline gate waits for exactly that.
          if (outageChanged(held, failure, isHidden))
            patchMachine(key, (machine) => ({
              ...machine,
              error: failure,
              answered: false,
              isRemembered: false,
              isHidden,
            }));
          return failure;
        }
      })().finally(() => {
        fleetReads.current.delete(flight);
        if (cancelled() && headCadence.current.get(key) === cadence) headCadence.current.delete(key);
        if (giveUp !== undefined) window.clearTimeout(giveUp);
        signal?.removeEventListener('abort', cancel);
      });
    },
    [patchMachine],
  );

  const nudgeProject = useCallback((key: string, root: string) => {
    setProjectNudges((current) => {
      const roots = new Map(current.get(key) ?? []);
      roots.set(root, (roots.get(root) ?? 0) + 1);
      return new Map(current).set(key, roots);
    });
  }, []);

  // Optimistically update the star, revert on failure, then reload gateway-owned order.
  const toggleStar = useCallback(
    (session: Session, conn: GatewayConn) => {
      const key = machineKey(conn);
      const api = clientFor(conn);
      const before = favoriteRank(session);
      const starring = before === null;
      const withRank = (rank: number | null) => (machine: FleetMachine) =>
        machine.sessions
          ? {
              ...machine,
              sessions: machine.sessions.map((row) =>
                row.id === session.id ? { ...row, favorite_rank: rank } : row,
              ),
            }
          : machine;
      patchMachine(key, (machine) =>
        withRank(starring ? nextFavoriteRank(machine.sessions ?? []) : null)(machine),
      );
      void api
        .setSessionFavorite(session.id, starring)
        .then(async (row) => {
          patchMachine(key, withRank(favoriteRank(row)));
          await loadMachine(conn);
          // The gateway ranks a star first. The pages read that order again even when
          // the machine window looks unchanged, or the row waits for the next message.
          const overview = api.projectsOverview();
          const root = overview?.projects.find((project) => project.project_id === session.project_id)?.root;
          nudgeProject(key, (session.project_id && root) || projectPath(session));
        })
        .catch(() => patchMachine(key, withRank(before)));
    },
    [loadMachine, nudgeProject, patchMachine],
  );

  // A down machine tile retries in place and reports only active progress or failure.
  const [retries, setRetries] = useState<ReadonlyMap<string, 'busy' | 'failed'>>(() => new Map());
  // Each tile's pending expiry, so a second press cancels the first press's word
  // instead of inheriting the moment it vanishes — and an unmount takes them all.
  const noteExpiry = useRef(new Map<string, number>());
  useEffect(
    () => () => {
      for (const timer of noteExpiry.current.values()) window.clearTimeout(timer);
      noteExpiry.current.clear();
    },
    [],
  );
  const retryMachine = useCallback(
    async (conn: GatewayConn) => {
      const key = machineKey(conn);
      const pending = noteExpiry.current.get(key);
      if (pending !== undefined) {
        window.clearTimeout(pending);
        noteExpiry.current.delete(key);
      }
      setRetries((current) => new Map(current).set(key, 'busy'));
      // A retry deadline is a failed attempt, not a cancellation of the screen's work.
      const failed = (await loadMachine(conn, undefined, RETRY_TIMEOUT_MS)) !== null;
      setRetries((current) => {
        const next = new Map(current);
        if (failed) next.set(key, 'failed');
        else next.delete(key);
        return next;
      });
      if (!failed) return;
      noteExpiry.current.set(
        key,
        window.setTimeout(() => {
          noteExpiry.current.delete(key);
          setRetries((current) => {
            if (current.get(key) !== 'failed') return current;
            const next = new Map(current);
            next.delete(key);
            return next;
          });
        }, RETRY_NOTE_MS),
      );
    },
    [loadMachine],
  );

  // Probe down machines independently and at most once each; never let an absent
  // gateway delay polling machines that answer.
  const reconnecting = useRef(new Map<string, () => void>());
  useEffect(
    () => () => {
      for (const cancel of reconnecting.current.values()) cancel();
      reconnecting.current.clear();
    },
    [],
  );
  const reconnectMachine = useCallback(
    (conn: GatewayConn) => {
      const key = machineKey(conn);
      if (reconnecting.current.has(key)) return;
      const deadline = new AbortController();
      reconnecting.current.set(key, () => deadline.abort());
      void loadMachine(conn, deadline.signal, RECONNECT_TIMEOUT_MS).finally(() => {
        reconnecting.current.delete(key);
      });
    },
    [loadMachine],
  );

  const load = useCallback(
    async (
      signal?: AbortSignal,
      background = false,
      // Which paired machines this load reads. A partial poll skips the streamed one.
      only: (conn: GatewayConn) => boolean = () => true,
      eventGateway?: string,
      onlyIfIdle = false,
    ) => {
      if (eventGateway !== undefined) gatewayRefreshes.current.add(eventGateway);
      if (background) {
        const started = pollStartedAt.current;
        if (started !== null && Date.now() - started < STALE_POLL_MS) return;
        pollStartedAt.current = Date.now();
      }
      // A machine already known dark is not part of this load at all: it is reconnected
      // BESIDE it, so it can neither hold the fleet's refresh open nor repaint a list it
      // is not in.
      const paired = connsRef.current;
      const dark = (conn: GatewayConn) => machineOutage(machineKey(conn)) !== null;
      // A machine that has not answered in THIS run is read under `COLD_PROBE_TIMEOUT_MS`:
      // its cached rows are on screen behind an outline, and the outline must resolve.
      const unconfirmed = (conn: GatewayConn) =>
        machinesRef.current.find((machine) => machineKey(machine.conn) === machineKey(conn))
          ?.answered !== true;
      await (async () => {
        do {
          // Read an event's own gateway, also when the event arrives during a partial poll.
          const queued = background ? new Set(gatewayRefreshes.current) : null;
          if (background) gatewayRefreshes.current.clear();
          const selected = paired.filter((conn) => {
            if (queued?.has(clientFor(conn).base)) return true;
            if (!only(conn)) return false;
            return !onlyIfIdle || ![...fleetReads.current].some((read) =>
              read.key === machineKey(conn) && !read.superseded && !read.signal?.aborted &&
              Date.now() - read.startedAt < STALE_POLL_MS,
            );
          });
          only = () => false;
          for (const conn of selected.filter(dark)) reconnectMachine(conn);
          await Promise.all(
            selected
              .filter((conn) => !dark(conn))
              .map((conn) =>
                loadMachine(conn, signal, unconfirmed(conn) ? COLD_PROBE_TIMEOUT_MS : undefined),
              ),
          );
          // A terminal or reconnect during a slow poll still needs one fresh read.
          // Ordinary timer ticks remain droppable, and every response can paint.
        } while (background && gatewayRefreshes.current.size > 0 && !signal?.aborted);
      })().finally(() => {
        if (background) pollStartedAt.current = null;
      });
    },
    [loadMachine, reconnectMachine],
  );

  const refreshHeads = useCallback((since: number, only: (conn: GatewayConn) => boolean, signal?: AbortSignal) => {
    void load(signal, false, (conn) => {
      const last = headCadence.current.get(machineKey(conn));
      return only(conn) && (!last || last.round <= since);
    });
  }, [load]);

  // Draft presence changes the gateway-owned order, so reload when it changes.
  const dirtyOverlay = useMemo(
    () =>
      Object.entries(draftMessages)
        .filter(([, message]) => draftMessageHasUnsent(message))
        .map(([key]) => key)
        .sort()
        .join('|'),
    [draftMessages],
  );

  // Rehydrate connection metadata without refetching rows when labels, IDs or recovered
  // addresses change.
  const fleetFacts = conns
    .map(
      (conn) =>
        `${conn.url}\u0000${conn.label ?? ''}\u0000${conn.id ?? ''}\u0000${(conn.alts ?? []).join(' ')}`,
    )
    .join('|');
  useEffect(() => {
    setMachines((current) => hydrateMachines(connsRef.current, current));
  }, [fleetFacts]);

  // Pairing changes rebuild the fleet; machines that stayed keep their rows.
  useEffect(() => {
    setMachines((current) => hydrateMachines(connsRef.current, current));
    setCreateError((held) =>
      held && connsRef.current.some((conn) => machineKey(conn) === held.key) ? held : null,
    );
  }, [fleetKey]);

  // Prime the list behind an open transcript once, using cached rows when available.
  const hasRows = machines.some((machine) => machine.sessions !== null);
  useEffect(() => {
    if (isVisible || hasRows) return;
    const controller = new AbortController();
    void load(controller.signal);
    return () => controller.abort();
  }, [fleetKey, hasRows, isVisible, load]);

  // Behind an open transcript this screen is mounted but invisible, and a list
  // nobody can see must not do fleet-wide work: this poll refetched every machine
  // every 5s and re-ran the filter and the sort of the whole fleet — under the
  // composer the reader was typing in. Becoming visible re-runs the effect, whose
  // first act is a full load, so the rows are fresh the moment they are back on
  // the glass.
  useEffect(() => {
    if (!isVisible) return;
    const controller = new AbortController();
    const refreshLiveStates = () => {
      const now = Date.now();
      const streamed = subscriptionsRef.current?.gatewayUrl;
      const checkStreamed = !fleetStreamingRef.current || now - lastWindowReadAt.current >= STREAMED_POLL_MS;
      if (checkStreamed) lastWindowReadAt.current = now;
      void load(controller.signal, true, (conn) => {
        if (clientFor(conn).base === streamed) return checkStreamed;
        const key = machineKey(conn);
        const cadence = headCadence.current.get(key);
        return key === activeScope.current || !cadence || cadence.unchanged < 3 ||
          now - cadence.startedAt >= QUIET_POLL_MS;
      }, undefined, true);
    };

    void load(controller.signal);
    lastWindowReadAt.current = Date.now();
    // The session-list request is also the reachability check. Drop overlapping polls
    // and do not trust mobile `visibilityState` as the sole visibility signal.
    const timer = window.setInterval(refreshLiveStates, 5_000);
    const stopWake = onWake(() => {
      // A stream ready after wake can do the active head read. If it never
      // arrives, HTTP still refreshes that machine without waiting for SSE.
      const now = Date.now();
      lastWindowReadAt.current = now;
      const streamed = subscriptionsRef.current?.gatewayUrl;
      const isStreamed = (conn: GatewayConn) => clientFor(conn).base === streamed;
      const since = headRound.current;
      refreshHeads(since, (conn) => !isStreamed(conn), controller.signal);
      window.clearTimeout(wakeHeadFallback.current);
      const ready = lastReady.current;
      if (ready && ready.gateway === streamed && ready.at >= now - 300) return;
      wakeHeadFallback.current = streamed ? window.setTimeout(() => {
        refreshHeads(since, isStreamed, controller.signal);
      }, WAKE_STREAM_WAIT_MS) : undefined;
    });
    return () => {
      controller.abort();
      window.clearTimeout(wakeHeadFallback.current);
      window.clearInterval(timer);
      stopWake();
    };
  }, [dirtyOverlay, fleetKey, isVisible, load, refreshHeads]);

  useEffect(() => {
    if (!isVisible) return;
    const timer = window.setInterval(() => setPageCheck((check) => check + 1), PROJECT_PAGE_CHECK_MS);
    return () => window.clearInterval(timer);
  }, [isVisible]);

  // Apply a successful gateway deletion to exactly the machine that owned it. The
  // gateway already answered which ids disappeared, so neither a session nor a project
  // removal re-downloads the fleet merely to rediscover that answer.
  const forgetSessions = useCallback(
    (conn: GatewayConn, ids: string[], project?: Pick<ProjectGroupView, 'projectId' | 'root'>) => {
      const api = clientFor(conn);
      for (const sid of ids) api.forgetDeletedSession(sid);

      const gone = new Set(ids);
      patchMachine(machineKey(conn), (machine) => {
        const rows = machine.sessions;
        const sessions = rows && gone.size > 0 ? rows.filter((row) => !gone.has(row.id)) : rows;
        let overview = machine.overview;
        if (project && overview) {
          const projects = overview.projects.filter((entry) =>
            project.projectId
              ? entry.project_id !== project.projectId
              : entry.root !== project.root,
          );
          if (projects.length !== overview.projects.length) {
            overview = {
              ...overview,
              projects,
              project_count: projects.length,
              session_count: projects.reduce((total, entry) => total + entry.session_count, 0),
              live_count: projects.reduce((total, entry) => total + entry.live_count, 0),
              awaiting_count: projects.reduce((total, entry) => total + entry.awaiting_count, 0),
              ...(typeof overview.unread_count === 'number' && {
                unread_count: projects.reduce((total, entry) => total + (entry.unread_count ?? 0), 0),
              }),
              ...(typeof overview.stopped_count === 'number' && {
                stopped_count: projects.reduce((total, entry) => total + (entry.stopped_count ?? 0), 0),
              }),
            };
          }
        }
        if (sessions === rows && overview === machine.overview) return machine;
        return { ...machine, sessions, overview };
      });
    },
    [patchMachine],
  );

  // Titles and badges can update in place. Starting a run changes its rank, so
  // refresh the canonical window as well. A settled frame also needs that read to
  // warm the finished transcript before replacing LIVE with NEW.
  const applyFleetFrame = useCallback(
    (event: SseEvent, gateway: string): boolean => {
      // A copied title frame lives in every watched session's replay ring. Its
      // `session_id` names that ring; `titled_session_id` names the row that changed.
      const sid =
        typeof event.titled_session_id === 'string'
          ? event.titled_session_id
          : typeof event.session_id === 'string'
            ? event.session_id
            : typeof event.sid === 'string'
              ? event.sid
              : '';
      if (!sid) return false;
      const keys = new Set(connsRef.current
        .filter((conn) => clientFor(conn).base === gateway)
        .map(machineKey));
      const holders = machinesRef.current.filter((machine) =>
        keys.has(machineKey(machine.conn)) && machine.sessions?.some((row) => row.id === sid),
      );
      let update: Partial<Session>;
      if (event.type === 'session.status') {
        if (typeof event.is_live !== 'boolean') return false;
        const isSettling = !event.is_live && holders.some((machine) =>
          machine.sessions?.some((row) => row.id === sid && row.live === true),
        );
        if (isSettling) {
          for (const { key, updates } of fleetReads.current) {
            if (keys.has(key)) updates.set(sid, null);
          }
          return false;
        }
        update = {
          live: event.is_live,
          is_awaiting_input: event.is_awaiting_input === true,
          awaiting_input_count:
            typeof event.awaiting_input_count === 'number' ? event.awaiting_input_count : 0,
          current_turn_id: typeof event.current_turn_id === 'string' ? event.current_turn_id : null,
        };
      } else if (typeof event.title === 'string' && event.title.length > 0) {
        update = { title: event.title };
      } else {
        return false;
      }
      for (const { key, updates } of fleetReads.current) {
        if (!keys.has(key)) continue;
        const previous = updates.get(sid);
        if (previous !== null || event.type === 'session.status')
          updates.set(sid, { ...previous, ...update });
      }
      const orderChanged =
        event.type === 'session.status' &&
        holders.some((machine) =>
          machine.sessions?.some((row) => row.id === sid && (row.live === true) !== update.live),
        );
      for (const machine of holders)
        patchMachine(machineKey(machine.conn), (current) =>
          current.sessions
            ? {
                ...current,
                sessions: current.sessions.map((row) =>
                  row.id === sid ? { ...row, ...update } : row,
                ),
              }
            : current,
        );
      return holders.length > 0 && !orderChanged;
    },
    [patchMachine],
  );

  const refreshGateway = useCallback(
    (gateway: string) => {
      void load(undefined, true, () => false, gateway);
    },
    [load],
  );

  // A NEW SESSION ORDER MOVES EVERY ROW: read the window and each project page again.
  const rereadOrder = useCallback(
    async (gateway: string) => {
      const machine = machinesRef.current.find((held) => clientFor(held.conn).base === gateway);
      if (!machine) return;
      await loadMachine(machine.conn);
      const key = machineKey(machine.conn);
      for (const project of clientFor(machine.conn).projectsOverview()?.projects ?? [])
        if (project.root) nudgeProject(key, project.root);
    },
    [loadMachine, nudgeProject],
  );

  useEffect(() => {
    // Same rule as the poll above: a lifecycle event does not repaint a list nobody is
    // looking at. Two kinds still read the order behind an open session, once each: a
    // turn that ends moves its row out of the running band, and a setting can change the
    // order. A phone then shows the new order before the list, so a tap cannot land on a
    // row that moves under it.
    if (!subscriptions) return;
    let refreshTimer: number | null = null;
    let readyTimer: number | undefined;
    const readWindow = () => {
      if (refreshTimer !== null) window.clearTimeout(refreshTimer);
      // Coalesce lifecycle bursts, then ask the gateway for its canonical order.
      refreshTimer = window.setTimeout(() => refreshGateway(subscriptions.gatewayUrl), 120);
    };
    const stopState = subscriptions.subscribeFleetState((streaming) => {
      fleetStreamingRef.current = streaming;
    });
    const unsubscribe = subscriptions.subscribeFleet((event) => {
      if (event.type === 'settings.changed') {
        void rereadOrder(subscriptions.gatewayUrl);
        return;
      }
      if (!isVisible) {
        if (event.type === 'session.status' && event.is_live === false) readWindow();
        return;
      }
      // Ready is sent after the server registered this subscriber. An HTTP open
      // alone can precede registration, and reconnects carry no replay.
      if (event.type === 'stream.ready') {
        const since = headRound.current;
        lastReady.current = { gateway: subscriptions.gatewayUrl, at: Date.now() };
        window.clearTimeout(wakeHeadFallback.current);
        window.clearTimeout(readyTimer);
        readyTimer = window.setTimeout(() => {
          refreshHeads(since, (conn) => clientFor(conn).base === subscriptions.gatewayUrl);
        }, 120);
        return;
      }
      if (event.type === 'event.elided') {
        readWindow();
        return;
      }
      if (event.type === 'session.deleted') {
        const sid = event.session_id ?? event.sid;
        if (!sid) return;
        for (const machine of machinesRef.current) {
          if (clientFor(machine.conn).base === subscriptions.gatewayUrl) {
            forgetSessions(machine.conn, [sid]);
          }
        }
        return;
      }
      // A created or forked session is a row this list does not hold yet, also when
      // another client made it. The frame names its project root: read the window
      // quietly for the totals, then only that project. Else read the whole window.
      if (event.type === 'session.created') {
        const root = (event as { root?: unknown }).root;
        const machine = machinesRef.current.find(
          (held) => clientFor(held.conn).base === subscriptions.gatewayUrl,
        );
        const known =
          typeof root === 'string' &&
          root !== '' &&
          machine?.overview?.projects.some((project) => project.root === root) === true;
        if (!machine || !known) {
          readWindow();
          return;
        }
        const key = machineKey(machine.conn);
        void loadMachine(machine.conn, undefined, undefined, true).then(() => nudgeProject(key, root));
        return;
      }
      if (FLEET_ROW_EVENTS.has(event.type)) {
        if (!applyFleetFrame(event, subscriptions.gatewayUrl)) readWindow();
        return;
      }
    });
    return () => {
      unsubscribe();
      stopState();
      fleetStreamingRef.current = false;
      if (refreshTimer !== null) window.clearTimeout(refreshTimer);
      window.clearTimeout(readyTimer);
    };
  }, [
    applyFleetFrame,
    forgetSessions,
    isVisible,
    loadMachine,
    nudgeProject,
    refreshGateway,
    refreshHeads,
    rereadOrder,
    subscriptions,
  ]);

  // A SENT MESSAGE MOVES ITS ROW AT ONCE, also behind the open session. The gateway
  // ranks a session by its newest message as soon as it accepts it, so read the window
  // now: the reader goes back to a list that already shows the new order. This is one
  // read for each message, not a poll, so a hidden list still does no repeated work.
  useEffect(
    () =>
      onTurnSubmitted((sid, gateway) => {
        sendingRows.current.delete(`${gateway}\u0000${sid}`);
        refreshGateway(gateway);
      }),
    [refreshGateway],
  );

  // A message has no gateway turn until the gateway starts it, seconds later, or
  // minutes when a phone uploads a recording first. Its row shows LIVE at once; a
  // failed message reads the gateway's own state back.
  useEffect(
    () =>
      onTurnSending((sid, gateway, isSending) => {
        const key = `${gateway}\u0000${sid}`;
        if (!isSending) {
          sendingRows.current.delete(key);
          refreshGateway(gateway);
          return;
        }
        sendingRows.current.add(key);
        applyFleetFrame({ type: 'session.status', session_id: sid, is_live: true }, gateway);
      }),
    [applyFleetFrame, refreshGateway],
  );

  useLayoutEffect(() => {
    const anchor = refreshAnchorRef.current;
    const viewport = listRef.current;
    refreshAnchorRef.current = null;
    if (!anchor || !viewport || viewport.scrollTop <= 2) return;
    const offset = rowOffset(viewport, anchor.id);
    if (offset !== null) viewport.scrollTop += offset - anchor.offset;
  }, [machines]);

  // A phone keeps this list mounted behind a session, but the hidden webview
  // may reset its scroller. Restore the last visible mark when it comes back,
  // once the rows are ready; a fresh gesture always takes precedence.
  const wasVisibleRef = useRef(isVisible);
  useLayoutEffect(() => {
    if (isVisible && !wasVisibleRef.current) restoredRef.current = false;
    wasVisibleRef.current = isVisible;
  }, [isVisible]);
  useLayoutEffect(() => {
    if (restoredRef.current || !isVisible) return;
    const mark = parkedListScroll();
    if (!mark) {
      restoredRef.current = true;
      return;
    }
    const viewport = listRef.current;
    if (!viewport) return;
    // A mark that cannot fit after every machine answered names rows that are
    // gone; retrying it on later paints would fight the reader.
    if (applyListScroll(viewport, mark, (id) => rowOffset(viewport, id)) || fleetState !== 'reading') {
      restoredRef.current = true;
      forgetListScroll();
    }
  });

  // The reader scrolling is the reader deciding: stop trying to restore.
  useListScrollPark(
    listRef,
    () => {
      restoredRef.current = true;
    },
    isVisible,
  );

  // AT THE TOP OF THE LIST, A PULL IS A QUESTION ABOUT SEARCH. The glass that opens
  // the search dialog sits in the far top corner of the app bar; the thumb already
  // reading this list has a gesture for it, and every native list answers it.
  usePullToSearch(listRef, hintRef, setPullPhase, onSearch);

  // A wheel spun over the transcript keeps moving the transcript when the pointer
  // drifts onto this list before the spin stops.
  useEffect(() => {
    const element = listRef.current;
    return element ? keepWheelSpin(element) : undefined;
  }, []);

  // THE QUESTION ON THE WIRE while the dialog is open: the settled needle, or the
  // RECENTS (`''`) while the field is blank, as the terminal's switcher lists them
  // before a word is typed. Words the pause has not settled yet ask nothing: recents
  // asked then would be a round trip nobody waits for.
  const searchQuestion = !isSearchOpen ? null : searchNeedle || (query.trim() ? null : '');
  const searchScope = useSessionSearchScope(conns, isSearchOpen, scope, clientFor);
  const searchFilter = searchScope.wire;

  // Ask once per settled question, abort superseded requests, ignore late answers by
  // key, and paint each machine as soon as its answer arrives.
  useEffect(() => {
    const needle = searchQuestion;
    if (needle === null) return;
    // WHICH MACHINES ARE EVEN ASKED. A gateway that is not answering is not asked a
    // question: neither the one whose list read failed nor the one that already ate a
    // whole search deadline in silence. Both still count as ASKED and answer at once as
    // unreached — dropping them silently would make the search look complete when part
    // of the fleet was never read (see `searchFanout`).
    const fanout = searchFanout(
      connsRef.current,
      machinesRef.current,
      searchFilter.machine,
      searchSilentRef.current,
    );
    setSearchAnswers({
      needle,
      scopeKey: searchFilter.key,
      asked: fanout.asked.filter(searchFilter.accepts),
      byMachine: new Map(fanout.dark.filter(searchFilter.accepts).map((key) => [key, UNREACHED])),
    });
    const reachable = fanout.ask.filter((conn) => searchFilter.accepts(machineKey(conn)));
    if (reachable.length === 0) return;
    const controller = new AbortController();
    searchControllerRef.current = controller;
    const answer = (key: string, entry: SearchAnswer) =>
      setSearchAnswers((prev) =>
        prev.needle === needle && prev.scopeKey === searchFilter.key
          ? { ...prev, byMachine: new Map(prev.byMachine).set(key, entry) }
          : prev,
      );
    for (const conn of reachable) {
      const key = machineKey(conn);
      const api = clientFor(conn);
      void (async () => {
        const found = await readSearchPage(api, needle, controller.signal, searchFilter.request(key));
        if (controller.signal.aborted) return;
        if (found === null) {
          // NOW KNOWN DARK. The next query skips this machine outright instead of
          // spending another `SEARCH_REACH_MS` rediscovering the same silence; its
          // next answered list read takes the mark off again (see `loadMachine`).
          searchSilentRef.current.add(key);
          answer(key, UNREACHED);
          return;
        }
        // The rows ride IN the answer, in the gateway's own order: a hit the paged list
        // has not loaded needs no second read.
        answer(key, {
          matches: found.matches, rows: found.sessions, reached: true,
          total: found.total, nextCursor: found.nextCursor,
        });
      })();
    }
    return () => {
      controller.abort();
      if (searchControllerRef.current === controller) searchControllerRef.current = null;
    };
  }, [searchQuestion, fleetKey, scope, searchFilter]);

  // WHAT IS TYPED VS WHAT WAS ASKED. `typed` is the field this frame; `searchNeedle` is
  // the needle every row, count and answer below belongs to. They differ only inside a
  // pause, and that difference is exactly what the row spends saying "searching..." —
  // the alternative was to re-filter, re-rank and re-count on every character, which is
  // the list jumping under the thumb a letter at a time.
  const typed = query.trim();
  const searching = typed.length > 0;
  // A NEEDLE HAS ACTUALLY BEEN ASKED, so the tally below counts a filtered list. Before
  // the first pause settles there is a query in the field and no question on the wire,
  // and a count then would be counting every session on the machine.
  const searched = searchNeedle.length > 0;
  // ONLY the answers to the needle on screen count. Anything filed under an older
  // needle is a superseded round trip, not a result.
  const live = searchAnswers.needle === searchNeedle && searchAnswers.scopeKey === searchFilter.key ? searchAnswers : null;
  const searchAsked = live?.asked ?? NO_MACHINES;
  const searchPages = [...(live?.byMachine.values() ?? [])];
  const searchHasMore = searchPages.some((answer) => answer.nextCursor !== null);
  const searchPaging = searchPages.some((answer) => answer.paging);
  const searchPageError = searchPages.some((answer) => answer.pageError);
  const searchTotal = searchPages.reduce((total, answer) => total + answer.total, 0);
  const loadMoreSearch = () => {
    const controller = searchControllerRef.current;
    if (!live || !controller || controller.signal.aborted || live.needle !== searchQuestion) return;
    for (const conn of connsRef.current) {
      const key = machineKey(conn);
      const entry = live.byMachine.get(key);
      if (!entry?.nextCursor || entry.paging) continue;
      const cursor = entry.nextCursor;
      const flight = JSON.stringify([live.scopeKey, live.needle, key, cursor]);
      if (searchPagesRef.current.has(flight)) continue;
      searchPagesRef.current.add(flight);
      const update = (change: (previous: SearchAnswer) => SearchAnswer) => {
        setSearchAnswers((previous) => {
          const answer = previous.byMachine.get(key);
          if (controller.signal.aborted || previous.needle !== live.needle ||
              previous.scopeKey !== live.scopeKey || answer?.nextCursor !== cursor) return previous;
          return { ...previous, byMachine: new Map(previous.byMachine).set(key, change(answer)) };
        });
      };
      update((previous) => ({ ...previous, paging: true, pageError: false }));
      void (async () => {
        const page = await readSearchPage(clientFor(conn), live.needle ?? '', controller.signal, {
          ...searchFilter.request(key), after: cursor,
        });
        if (page === null) {
          update((previous) => ({ ...previous, paging: false, pageError: true }));
          return;
        }
        update((previous) => ({
          ...previous,
          rows: [...new Map([...previous.rows, ...page.sessions].map((row) => [row.id, row])).values()],
          matches: [...new Map([...previous.matches, ...page.matches].map((match) => [match.sessionId, match])).values()],
          total: page.total, nextCursor: page.nextCursor, paging: false, pageError: false,
        }));
      })().finally(() => {
        searchPagesRef.current.delete(flight);
      });
    }
  };
  const searchAnswered = useMemo(
    () => new Set(searchAsked.filter((key) => live?.byMachine.has(key) === true)),
    [live, searchAsked],
  );
  // STILL ASKING — the field is ahead of the needle the list answers (inside the pause),
  // no question has been filed yet, or a machine that was asked has yet to come back.
  // The recents are asked the same way. This is the one fact the screen owed the reader
  // and did not have.
  const searchPending =
    isSearchOpen &&
    (typed !== searchNeedle || live === null || searchAnswered.size < searchAsked.length);
  // The machines that were ASKED and never answered — dark before the question was put,
  // or silent past `SEARCH_REACH_MS`. Kept apart from the ones that answered with
  // nothing, because "I looked and found nothing" and "you never heard from me" are
  // different facts and only the first one is a result.
  const searchUnreached = useMemo(
    () => new Set(searchAsked.filter((key) => live?.byMachine.get(key)?.reached === false)),
    [live, searchAsked],
  );
  // What an empty list is ALLOWED to say once the search has settled. A fleet that did
  // not answer has not looked, so "nothing matches that" would be a verdict nobody
  // reached — the same lie the in-flight case used to tell, one round trip later.
  const emptySearchStatus = searchPending
    ? searching
      ? 'Searching...'
      : searchAsked.length > 1
        ? `Reading recent sessions: ${searchAnswered.size} of ${searchAsked.length} machines.`
        : 'Reading recent sessions...'
    : searchUnreached.size === 0
      ? searching ? 'No matching sessions' : 'No recent sessions'
      : searchUnreached.size < searchAsked.length
        ? searching
          ? 'No matches on the machines that answered.'
          : `No recent sessions on the machines that answered. ${searchUnreached.size} did not answer.`
        : searchAsked.length > 1
          ? 'No machine answered.'
          : 'This machine did not answer.';
  const matches = useMemo(() => {
    if (!live) return null;
    const byId = new Map<string, SessionMatch>();
    for (const entry of live.byMachine.values())
      for (const match of entry.matches) byId.set(match.sessionId, match);
    return byId;
  }, [live]);
  // The rows each machine's answer carried, per machine key, in the gateway's own order:
  // the recents, or what the query matched. Kept beside the list instead of merged into
  // it: the 10s poll rewrites `machine.sessions` from the gateway's own paged answer.
  const searchRows = useMemo(() => {
    const byMachine = new Map<string, Session[]>();
    if (live) for (const [key, entry] of live.byMachine) byMachine.set(key, entry.rows);
    return byMachine;
  }, [live]);

  const inScope = useMemo(() => scopedMachines(machines, scope), [machines, scope]);

  // What there is to paint, which is not the same question as whether the gateway has
  // spoken. Saved rows go up in the first frame, so a cold start opens on the picture it
  // closed on (`SessionsScreen.paging.test`, `SessionsScreen.ordering.test`), and only a
  // scope with no rows at all and nothing answered yet has nothing to show. `null` is
  // that state: the skeleton stands in for rows nobody has, never for rows nobody has
  // confirmed yet. A scope that is no longer reading has its answer, empty or not.
  const sessions = useMemo(() => {
    if (machines.length === 0) return [];
    const rows = inScope.flatMap((machine) => machine.sessions ?? []);
    return inScope.some((machine) => machine.sessions !== null) || fleetState !== 'reading'
      ? rows
      : null;
  }, [inScope, machines.length, fleetState]);

  // ROWS SKIP LAYOUT OFF SCREEN ONLY AFTER ONE FULL LAYOUT, AND ONLY WHERE THE ENGINE
  // DRAWS AHEAD (see `SessionRow`). Every row records its real height on its first layout,
  // so `data-rows-settled` can turn on `content-visibility:auto` without a scroll restore
  // measuring placeholders. Chromium keeps about a screen of rows drawn past this
  // scroller's edges. WebKit draws only the rows inside it: on an iOS 18 simulator, fast
  // flings then showed more frames with rows not yet drawn at the leading edge, for 5-10 ms
  // saved on the way back. So one row half a screen below the fold asks the engine first,
  // and the flag goes on only when the engine draws that row. A list too short to hold such a row
  // waits for more rows: another machine's sessions or an opened group. The flag is DOM
  // state, so it renders nothing.
  const isListShown = sessions !== null;
  useEffect(() => {
    const viewport = listRef.current;
    if (!isListShown || !viewport) return;
    let frame = 0;
    const afterTwoFrames = (then: () => void) => {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(() => {
        frame = requestAnimationFrame(then);
      });
    };
    // The row that is asking the engine right now, so an unmount can clean it.
    let asking: HTMLElement | null = null;
    const settle = () => {
      const edge = viewport.getBoundingClientRect().bottom + viewport.clientHeight / 2;
      const probe = Array.from(viewport.querySelectorAll<HTMLElement>('[data-session-row]')).find(
        (row) => row.getBoundingClientRect().top >= edge,
      );
      if (!probe) return;
      rowsAdded.disconnect();
      // The row skips its contents, so the row's first child is the one that knows.
      const cell = probe.firstElementChild;
      if (!cell || typeof cell.checkVisibility !== 'function') return;
      // ONE ROW ASKS, NOT THE LIST. The flag on the scroller restyles every row, and WebKit,
      // which answers no, spent one long task of about 0.6 s on 526 rows to turn it on and off.
      asking = probe;
      probe.style.contentVisibility = 'auto';
      afterTwoFrames(() => {
        const isDrawnAhead = cell.checkVisibility({ contentVisibilityAuto: true });
        probe.style.removeProperty('content-visibility');
        asking = null;
        if (isDrawnAhead) viewport.setAttribute('data-rows-settled', '');
      });
    };
    const rowsAdded = new MutationObserver(() => afterTwoFrames(settle));
    rowsAdded.observe(viewport, { childList: true, subtree: true });
    afterTwoFrames(settle);
    return () => {
      rowsAdded.disconnect();
      cancelAnimationFrame(frame);
      asking?.style.removeProperty('content-visibility');
      viewport.removeAttribute('data-rows-settled');
    };
  }, [isListShown]);

  // THE LIST NEVER FILTERS. It shows every session on each machine in scope, in the
  // gateway's order; a search answers in its own dialog (`SessionSearchDialog`), so the
  // list's rows, scroll position and open projects stay as the reader left them.
  const listed = useMemo(
    () =>
      inScope.map((machine) => ({
        machine,
        sessions: (machine.sessions ?? []).filter(
          (session) => !clientFor(machine.conn).isSessionDeleted(session.id),
        ),
      })),
    [inScope],
  );

  // The row the transcript beside this list belongs to, named the way a row names
  // itself. A STRING in the row context rather than the connection it came from:
  // that context is memoised, and an object would re-render every row per paint.
  const openRow = openSession ? sessionRowKey(openSession.conn, openSession.sid) : null;
  const openSid = openSession?.sid ?? null;

  // WHAT THE SEARCH FOUND is each machine's own answer: the recents while the field is
  // blank, else the sessions the query matched, both in the gateway's order. Filtering
  // happens INSIDE each machine: two checkouts of the same repo on two machines are two
  // projects, and a folder name never merges them.
  //
  // The recents use the list's own recency: the newest message first. Keep the open row
  // available when it falls outside the gateway's recent window, but do not pin it ahead
  // of newer work.
  const found = useMemo(() => {
    if (!isSearchOpen) return [];
    const needle = searchNeedle.toLowerCase();
    return inScope.filter((machine) => searchFilter.accepts(machineKey(machine.conn))).map((machine) => {
      const api = clientFor(machine.conn);
      const answered = (searchRows.get(machineKey(machine.conn)) ?? []).filter(
        (session) => !api.isSessionDeleted(session.id),
      );
      const isOpen = (session: Session) => sessionRowKey(machine.conn, session.id) === openRow;
      // The recents are painted as the gateway answered them: freshest first. Newer work
      // can push the open session out of their window; the row this device holds for it
      // stands in, because the session in use is recent work.
      if (!needle) {
        const open =
          answered.find(isOpen) ??
          (openSid !== null &&
          sessionRowKey(machine.conn, openSid) === openRow &&
          !api.isSessionDeleted(openSid)
            ? (machine.sessions?.find(isOpen) ?? api.cachedSession(openSid))
            : null);
        const rows = open && searchFilter.includes(machine.conn, open)
          ? [open, ...answered.filter((session) => session.id !== open.id)]
          : answered;
        return { machine, sessions: sessionOrder(rows) };
      }
      const draftFor = (session: Session) => draftMessages[draftMessageKey(api.base, session.id)];
      // The one thing no gateway can match: the words and file names waiting in THIS
      // device's composer. A loaded row whose unsent draft holds the query joins the
      // answer, in the same recency order.
      const answeredIds = new Set(answered.map((session) => session.id));
      const drafted = (machine.sessions ?? []).filter(
        (session) =>
          !answeredIds.has(session.id) &&
          !api.isSessionDeleted(session.id) &&
          searchFilter.includes(machine.conn, session) &&
          draftSearchText(draftFor(session)).includes(needle),
      );
      return { machine, sessions: sessionOrder([...answered, ...drafted]) };
    });
  }, [isSearchOpen, inScope, searchNeedle, searchRows, draftMessages, openRow, openSid, searchFilter]);

  // A search is a FLEET question: it runs on every machine in scope, so the dialog
  // reports what came back and from how many of them.
  const searchCounts = useMemo(() => searchTally(found), [found]);

  // Apply every canonical response immediately, including live and recent arrivals.
  const visible = useMemo(
    () => (sessions === null ? null : listed.flatMap((entry) => entry.sessions)),
    [listed, sessions],
  );

  // A visit remains read after the pane closes, even if a paged row or a fleet read
  // still carries the old NEW. Later answers are counted above that visit's floor.
  const isRowUnread = useCallback(
    (conn: GatewayConn, session: Session) =>
      sessionRowKey(conn, session.id) !== openRow &&
      unreadAfterVisit(session, readFloors.get(sessionRowKey(conn, session.id))) > 0,
    [openRow, readFloors],
  );
  // A row read to its newest answer HERE: open beside the list, or visited since. The
  // gateway keeps counting it as new until its read mark returns with the next overview.
  const isRowSeen = useCallback(
    (conn: GatewayConn, session: Session) => {
      const key = sessionRowKey(conn, session.id);
      return key === openRow || (readFloors.get(key) ?? -1) >= answeredTurnCount(session);
    },
    [openRow, readFloors],
  );
  // Per-machine tallies for the strip and the machine headers.
  const tallies = useMemo(
    () =>
      new Map(
        machines.map((machine) => [
          machineKey(machine.conn),
          machineCounts(
            machine,
            sessionIsLive,
            (session) => isRowUnread(machine.conn, session),
            readSinceCounted(machine, (session) => isRowSeen(machine.conn, session)),
          ),
        ]),
      ),
    [machines, isRowUnread, isRowSeen],
  );
  const scopeMachine = scope
    ? (machines.find((machine) => machineKey(machine.conn) === scope) ?? null)
    : null;

  // Hide repeated failures without changing the saved order or stopping recovery probes.
  const switcherMachines = useMemo(() => {
    const ordered = machines.filter((machine) => !machine.isHidden);
    const primaryIndex = primaryKey
      ? ordered.findIndex((machine) => machineKey(machine.conn) === primaryKey)
      : -1;
    if (primaryIndex > 0) ordered.unshift(...ordered.splice(primaryIndex, 1));
    return ordered;
  }, [machines, primaryKey]);

  // A machine the reader turns to is read at once. Its rows on screen can be one poll old,
  // and that poll is the news the reader came for.
  const selectScope = useCallback(
    (next: string | null) => {
      setScopePick(next);
      const conn = connsRef.current.find((paired) => machineKey(paired) === next);
      if (conn && machineOutage(machineKey(conn)) === null) void loadMachine(conn);
    },
    [loadMachine],
  );

  // ONE folder browser, opened from wherever the machine is named: the row above the card
  // when the list is scoped, and that machine's own band in the fleet view. It is anchored
  // on the button that was pressed, so the anchor travels with the verb.
  const openProjectFolder = useCallback((machine: FleetMachine, anchor: HTMLElement) => {
    const at = menuPosition(anchor.getBoundingClientRect(), BROWSE_WIDTH);
    if (!at) return;
    setProjectFolder({ conn: machine.conn, at });
  }, []);

  const createSession = useCallback(
    // `groupId`: the reader asked on a GROUP's band, so the session is minted inside
    // that group and the new row appears at the top of the band they started it in.
    async (on: GatewayConn, root: string, groupId?: string) => {
      const client = clientFor(on);
      const at = creationKey(client.base, root, groupId);
      setCreateError(null);
      try {
        const idempotencyKey = createAttempt(createKeysRef.current, at);
        setCreating({ at, label: 'Creating...' });
        const session = await client.createSession({ root, groupId, idempotencyKey });
        createKeysRef.current.delete(at);
        // Open before refreshing the fleet. The full list walk is background work,
        // while the session the reader just requested is their immediate destination.
        if (session.id) await onOpen(on, session.id, true);
        void load();
      } catch (cause) {
        setCreateError({ key: machineKey(on), message: (cause as Error).message });
      }
      setCreating(null);
    },
    [load, onOpen],
  );

  /** Copy the whole conversation and open the fork without waiting for the fleet read. */
  const forkSession = useCallback(
    async (session: Session, conn: GatewayConn) => {
      const forked = await clientFor(conn).forkSession(session.id);
      if (forked.id) await onOpen(conn, forked.id, true);
      void load();
    },
    [load, onOpen],
  );

  // The unit is the group ON THIS MACHINE, never "this project everywhere": the same
  // repo checked out on two machines is two projects and two deletes. A saved project is
  // one gateway request; a root-only group keeps the existing complete, best-effort walk.
  const removeProject = useCallback(
    async (project: ProjectGroupView, conn: GatewayConn) => {
      const api = clientFor(conn);
      if (project.projectId) {
        const deleted = await api.deleteProject(project.projectId);
        forgetSessions(conn, deleted, project);
        return;
      }

      const ids = await projectSessionIds(api, project.root);
      const gone: string[] = [];
      let failed = 0;
      for (const sid of ids) {
        try {
          await api.deleteSession(sid);
          gone.push(sid);
        } catch {
          failed += 1;
        }
      }
      // A partial fan-out is exactly known too: successful ids leave while refusals keep
      // their rows. Only a complete answer removes the project itself from the overview.
      forgetSessions(conn, gone, failed === 0 ? project : undefined);
      if (failed > 0) throw new Error(`${failed} of ${ids.length} sessions could not be deleted.`);
    },
    [forgetSessions],
  );

  // Rename only the affected project. The next poll reconciles the overview.
  const projectActions = useMemo<ProjectActions>(
    () => ({
      rename: async (conn, group, name) => {
        await clientFor(conn).updateProject(group.projectId, { name });
        patchMachine(machineKey(conn), (machine) => {
          const overview = machine.overview;
          if (!overview) return machine;
          const projects = overview.projects.map((entry) =>
            entry.project_id === group.projectId ? { ...entry, name } : entry,
          );
          return { ...machine, overview: { ...overview, projects } };
        });
      },
      move: (conn, group, at) => setProjectFolder({ conn, at, project: group }),
      remove: (conn, group) => removeProject(group, conn),
    }),
    [patchMachine, removeProject],
  );

  const startDelete = useCallback(
    (session: Session, conn: GatewayConn, ids?: string[], heights?: Record<string, number>) => {
      setRowAction({ mode: 'delete', session, conn, ...(ids && ids.length > 1 && { ids, heights }) });
      setActionError(null);
    },
    [],
  );

  // Dismissable even mid-request. A delete already on the wire cannot be taken back, but
  // the row must never trap the screen for the full timeout of an unreachable machine.
  const cancelDelete = useCallback(() => {
    setRowAction(null);
    setActionError(null);
  }, []);

  const renameSession = useCallback(
    async (session: Session, conn: GatewayConn, title: string) => {
      const api = clientFor(conn);
      const key = machineKey(conn);
      // The gateway echoes the row it stored, so the new name arrives WITH the answer.
      // Ordering stays untouched: a row that jumps from under the thumb the instant it
      // is named reads as a bug, and the poll re-ranks it soon enough.
      const sid = session.id;
      const renamed = await api.renameSession(sid, title);
      patchMachine(key, (machine) => {
        const rows = machine.sessions;
        if (!rows || !rows.some((row) => row.id === sid)) return machine;
        return {
          ...machine,
          sessions: rows.map((row) =>
            row.id === sid ? { ...row, title, ...renamed, id: sid } : row,
          ),
        };
      });
    },
    [patchMachine],
  );

  const archiveSession = useCallback(
    async (session: Session, conn: GatewayConn, away: boolean) => {
      const sid = session.id;
      // The gateway stamps the row and echoes it back, so the band that paints the
      // other side of the archive lets the row go on the next paint, without a refetch.
      const moved = await clientFor(conn).setSessionArchived(sid, away);
      patchMachine(machineKey(conn), (machine) => {
        const rows = machine.sessions;
        if (!rows || !rows.some((row) => row.id === sid)) return machine;
        return {
          ...machine,
          sessions: rows.map((row) =>
            row.id === sid ? { ...row, ...moved, id: sid } : row,
          ),
        };
      });
      return moved;
    },
    [patchMachine],
  );

  async function commitDelete() {
    if (rowAction?.mode !== 'delete') return;
    const action = rowAction;
    setActionBusy(true);
    setActionError(null);
    const ids = action.ids ?? [];
    try {
      // Regression, user report: deleting one session used to end in `load()`, a full
      // walk of every paired machine. The DELETE already names the one row to forget.
      const api = clientFor(action.conn);
      const anchor = action.session.id;
      // The confirm stands on the anchor row, so it goes last: a refusal keeps the row
      // and its note, and Yes retries only the sessions that remain.
      const others = ids.filter((sid) => sid !== anchor);
      const gone: string[] = [];
      const kept: string[] = [];
      await deleteOtherSessions(api, others, gone, kept);
      if (kept.length > 0) {
        forgetSessions(action.conn, gone);
        const remaining = { ...action, ids: [anchor, ...kept] };
        setRowAction((current) => (current === action ? remaining : current));
        setActionError(`${kept.length} of ${others.length + 1} sessions could not be deleted.`);
      } else {
        await api.deleteSession(anchor);
        forgetSessions(action.conn, [...gone, anchor]);
        setRowAction((current) => (current === action ? null : current));
      }
    } catch (cause) {
      setActionError((cause as Error).message);
    }
    setActionBusy(false);
  }

  // Deleting ONE session is confirmed IN the row, so the confirm has to reach
  // `commitDelete` from inside a memoised row. Through a ref, not a fresh
  // closure per paint: that would re-render every row of a 700-row list on
  // every poll.
  const commitRef = useRef<() => void>(() => {});
  useLayoutEffect(() => {
    commitRef.current = () => void commitDelete();
  });
  const confirmDelete = useCallback(() => commitRef.current(), []);
  const deleting = rowAction?.mode === 'delete' ? rowAction : null;
  // THE OPEN SESSION'S ROW runs the Session verbs of the C-x keys and the palette.
  const openSessionRow = openSession
    ? machines
        .find((machine) => machineKey(machine.conn) === machineKey(openSession.conn))
        ?.sessions?.find((row) => row.id === openSession.sid)
    : undefined;
  const row = openSessionRow;
  const openRoot = row?.root;
  const notices = useNotices();
  // The import of a snapshot: the file picker, then the new session opens as a created one does.
  const sessionImport = useSessionImport(notices);
  const openImport = sessionImport.open;
  const importSnapshot = useCallback(
    (conn: GatewayConn, root: string, groupId?: string) =>
      openImport(clientFor(conn), { root, groupId }, (session) => {
        if (session.id) void onOpen(conn, session.id, true);
        void load();
      }),
    [openImport, onOpen, load],
  );
  useCommands({
    'new-session':
      !!openSession && !!openRoot && (() => createSession(openSession.conn, openRoot, row?.group_id ?? undefined)),
    'import-session':
      !!openSession && !!openRoot && (() => importSnapshot(openSession.conn, openRoot, row?.group_id ?? undefined)),
    'fork-session': !!openSession && !!row && row.turn_count > 0 && (() => forkSession(row, openSession.conn)),
    'archive-session': !!openSession && !!row && (() => archiveSession(row, openSession.conn, !row.archived_at)),
    // The delete is confirmed in the row, so it needs the list on screen.
    'delete-session': isVisible && !!openSession && !!row && (() => startDelete(row, openSession.conn)),
  });
  // The export of a row: the formats under the row action, then a toast with the result.
  const sessionExport = useSessionExport(notices);
  const openExport = sessionExport.open;
  const exportRow = useCallback(
    (session: Session, conn: GatewayConn, anchor: HTMLElement) =>
      openExport(clientFor(conn), { id: session.id, title: session.title ?? '' }, anchor.getBoundingClientRect()),
    [openExport],
  );
  const rowCommands = useMemo<SessionRowCommands>(
    () => ({
      open: onOpen,
      read: noteOpenedRead,
      rename: renameSession,
      fork: forkSession,
      exportSession: exportRow,
      archive: archiveSession,
      requestDelete: startDelete,
      toggleStar,
    }),
    [onOpen, noteOpenedRead, renameSession, forkSession, exportRow, archiveSession, startDelete, toggleStar],
  );
  const rowActions = useMemo<SessionListActions>(
    () => ({
      commands: rowCommands,
      deletion: {
        target: deleting,
        isBusy: actionBusy,
        error: actionError,
        confirm: confirmDelete,
        cancel: cancelDelete,
      },
    }),
    [rowCommands, deleting, actionBusy, actionError, confirmDelete, cancelDelete],
  );
  const projectCreation = useMemo<ProjectCreation>(
    () => ({ state: creating, start: createSession, importSnapshot }),
    [creating, createSession, importSnapshot],
  );

  const pageSize = useSessionsPerPage();
  // The last "collapse all" or "expand all" from the Projects header.
  const [foldAll, setFoldAll] = useState<{ open: boolean; at: number }>();

  // The list builds its groups from the gateway's project overviews, and the search dialog
  // builds them from the complete local match set. Both stay inside their own machine.
  const sections = useMemo(
    () =>
      listed.map((entry) => ({
        machine: entry.machine,
        // Carry page agreement with each machine entry.
        reading: {
          pageSize,
          isVisible,
          reads: machineReads.get(machineKey(entry.machine.conn)) ?? 0,
          pageCheck,
          nudges: projectNudges.get(machineKey(entry.machine.conn)),
          foldAll,
        },
        // Keep canonical gateway paths for identity and creation; shorten only for paint.
        groups: projectGroups(
          entry.machine.overview,
          entry.sessions,
          (session) => isRowUnread(entry.machine.conn, session),
          readSinceCounted(entry.machine, (session) => isRowSeen(entry.machine.conn, session)),
          stoppedReadSinceCounted(entry.machine, (session) => isRowSeen(entry.machine.conn, session)),
        ),
      })),
    [listed, pageSize, isVisible, isRowUnread, isRowSeen, machineReads, pageCheck, projectNudges, foldAll],
  );
  const foundSections = useMemo(
    () =>
      found.map((entry) => {
        const groups = searchGroups(entry.sessions, (session) =>
          isRowUnread(entry.machine.conn, session),
        );
        return {
          machine: entry.machine,
          searchSessions: entry.sessions,
          // An open dialog is on the glass, whatever the list behind it is doing.
          reading: {
            pageSize,
            isVisible: true,
          },
          groups,
        };
      }),
    [found, pageSize, isRowUnread],
  );

  // THE ROW THE SEARCH PANE SHOWS: the one the reader last pressed while it is still a
  // result, else the session in use when the list holds it, else the first row. The recents
  // have the pane too, because the dialog is always split, as the terminal switcher is. The
  // pane is never empty beside a list, and it starts where the switcher's cursor does: on
  // the session the reader is in.
  // The arrow keys pick a row too, with or without a query, so the pick lasts until the
  // dialog closes.
  const [previewPick, setPreviewPick] = useState<string | null>(null);
  if (!isSearchOpen && previewPick !== null) setPreviewPick(null);
  // The rows in the order the dialog paints them: flat, machine by machine.
  const foundRows = useMemo(
    () =>
      foundSections.flatMap(({ machine, searchSessions }) =>
        searchSessions.map((session) => ({ session, conn: machine.conn })),
      ),
    [foundSections],
  );
  const openResult = useCallback(({ conn, session }: { conn: GatewayConn; session: Session }) => {
    rowCommands.read?.(conn, session);
    void rowCommands.open(conn, session.id);
  }, [rowCommands]);
  const preview = useMemo(
    () =>
      foundRows.find(({ session }) => session.id === previewPick) ??
      foundRows.find(({ session, conn }) => sessionRowKey(conn, session.id) === openRow) ??
      foundRows[0] ??
      null,
    [foundRows, previewPick, openRow],
  );
  const previewId = preview?.session.id ?? null;
  // Up and Down move the pick one row, as in the terminal switcher; it stops at either end.
  const movePreview = useCallback(
    (step: 1 | -1) => {
      const at = foundRows.findIndex(({ session }) => session.id === previewId);
      const next = foundRows[Math.min(Math.max(at + step, 0), foundRows.length - 1)];
      if (next) setPreviewPick(next.session.id);
    },
    [foundRows, previewId],
  );
  const openPreview = useCallback(() => {
    if (preview) openResult(preview);
  }, [preview, openResult]);
  const openPreviewMessage = useCallback((hit?: SessionMatchHit) => {
    if (!preview || !hit?.turnId) {
      openPreview();
      return;
    }
    rowCommands.read?.(preview.conn, preview.session);
    void onOpen(preview.conn, preview.session.id, false, {
      turnId: hit.turnId,
      turnPosition: hit.turnPosition,
      side: hit.side,
      part: hit.part,
      terms: hit.turnPosition === undefined ? [] : searchTerms(searchNeedle),
    });
  }, [onOpen, openPreview, preview, rowCommands, searchNeedle]);
  // The newest messages of the previewed session. The pane shows them whenever no message
  // matches, before and during a query, as the terminal switcher does. The read waits
  // until the selection rests, and a new turn or status change reads the session again.
  const [recentAnswers, setRecentAnswers] = useState<ReadonlyMap<string, readonly ForkPoint[] | 'failed'>>(
    () => new Map(),
  );
  const previewConn = preview?.conn ?? null;
  const recentKey = preview
    ? [
        sessionRowKey(preview.conn, preview.session.id),
        preview.session.modified_at ?? '',
        preview.session.current_turn_id ?? '',
      ].join('\u0000')
    : null;
  const isRecentHeld = recentKey !== null && recentAnswers.has(recentKey);
  useEffect(() => {
    if (!isSearchOpen || !previewConn || !previewId || recentKey === null || isRecentHeld) return;
    const controller = new AbortController();
    const settle = (turns: readonly ForkPoint[] | 'failed') => {
      if (controller.signal.aborted) return;
      setRecentAnswers((held) => new Map(held).set(recentKey, turns));
    };
    const timer = setTimeout(() => {
      clientFor(previewConn)
        .forkPoints(previewId, controller.signal)
        .then(settle, () => settle('failed'));
    }, RECENT_DELAY_MS);
    return () => {
      clearTimeout(timer);
      controller.abort();
    };
  }, [isSearchOpen, previewConn, previewId, recentKey, isRecentHeld]);
  const recent = (recentKey !== null ? recentAnswers.get(recentKey) : undefined) ?? 'loading';
  // The list's rows answer no query: the search has its own rows, in its own dialog.
  // Starred sessions of the machines in scope, by the order their stars were given.
  const pinned = useMemo<PinnedRow[]>(
    () =>
      listed
        .flatMap(({ machine, sessions: rows }) =>
          rows
            .filter((session) => isFavorite(session) && !sessionIsArchived(session))
            .map((session) => ({ conn: machine.conn, session })),
        )
        .sort((a, b) => (favoriteRank(a.session) ?? 0) - (favoriteRank(b.session) ?? 0)),
    [listed],
  );
  const rowContext = useMemo<SessionRowsContext>(
    () => ({
      getClient: clientFor,
      drafts: draftMessages,
      needle: '',
      actions: rowActions,
      openRow,
      readFloors,
      previewId: null,
      preview: null,
    }),
    [draftMessages, rowActions, openRow, readFloors],
  );
  const foundContext = useMemo<SessionRowsContext>(
    () => ({
      ...rowContext,
      needle: searchNeedle,
      previewId,
      preview: searching ? setPreviewPick : null,
    }),
    [rowContext, searchNeedle, previewId, searching],
  );

  // Report only reachability transitions, and only a total fleet outage. This prevents
  // a dead-gateway mount loop while allowing degraded multi-machine lists.
  const loadError = fleetError(machines);
  const reportedError = useRef<string | null | undefined>(undefined);
  useEffect(() => {
    if (reportedError.current === undefined && loadError === null) {
      reportedError.current = null;
      return;
    }
    if (reportedError.current === loadError) return;
    reportedError.current = loadError;
    onUnreachable?.(loadError);
  }, [loadError, onUnreachable]);

  // THE DESK STANDS THIS LIST IN A SIDEBAR. `App` puts it in a fixed 26rem column beside the
  // transcript — the list is always there, the conversation fills the rest — so what
  // the phone paints is what the desk paints: projects above the machine switch,
  // flush to the column's edges. The page inset, the second fleet index that
  // stood beside a 1400px table and the table's own fixed columns all went with it; a
  // row answers its width to the list it is in (`@container`), not to the window.
  const isDesk = useDeskRail();
  // A thumb reaches the bottom of the glass; a pointer reads the list from the top.
  const newSessionAtTop = useMouseDensity();

  const showStrip = machines.length > 0;

  // ONE VERB, ONE PLACE: the Projects header over the list it adds to. It adds to the
  // machine the switch has picked.
  const projectsVerb =
    scopeMachine && !scopeMachine.error ? (
      <MachineProjectsButton
        machine={machineLabel(scopeMachine.conn)}
        onPress={(anchor) => openProjectFolder(scopeMachine, anchor)}
      />
    ) : null;
  // A new session starts in the project the picked machine moved in last.
  const newSessionRoot =
    scopeMachine && !scopeMachine.error ? (machineProject(scopeMachine)?.path ?? null) : null;
  const newSessionRow =
    newSessionRoot && scopeMachine ? (
      <NewSessionRow
        where={newSessionRoot.split('/').filter(Boolean).pop() ?? newSessionRoot}
        isBusy={creating?.at === creationKey(clientFor(scopeMachine.conn).base, newSessionRoot)}
        disabled={creating !== null}
        onPress={() => void createSession(scopeMachine.conn, newSessionRoot)}
      />
    ) : null;
  // The folder browser's machine, read from the fleet on each render, so its known
  // roots follow the list.
  const folderMachine = projectFolder
    ? machines.find((machine) => machineKey(machine.conn) === machineKey(projectFolder.conn))
    : undefined;
  if (loadError) return null;

  // ONE MACHINE SWITCH under the list. The search dialog offers the same choice as a
  // picker (`searchMachine`), because a search asks the machine the switch has picked.
  const machineSwitch = (
    <div role="group" aria-label="Machines" className="flex min-w-0 flex-1">
      <MachineSwitcher>
        {/* The machine tabs are the groups, and exactly one is always active. */}
        {switcherMachines.map((machine) => {
          const key = machineKey(machine.conn);
          const tally = tallies.get(key);
          const name = machineLabel(machine.conn);
          // Before the hiding threshold, a failed machine remains available for retry.
          // A successful response restores a hidden machine to its saved position.
          const read = machineRead(machine);
          const isDown = read === 'down';
          const isChecking = read === 'reading';
          const retry = isDown ? retries.get(key) : undefined;
          return (
            <MachineTab
              key={key}
              isOn={scope === key}
              unread={tally?.unread ?? 0}
              lastActivityAt={machineLastActivity(machine)}
              isDown={isDown}
              // WHILE CONNECTING, SAY SO — in the tile, where a finger is. The pending
              // state used to live in `title=` alone, an attribute that does not exist on
              // touch, so a phone showed a bare machine name for as long as the read took.
              note={
                retry === 'busy'
                  ? 'Reconnecting…'
                  : retry === 'failed'
                    ? 'Unable to connect'
                    : isChecking
                      ? 'Connecting…'
                      : null
              }
              // Only the FAILURE is error ink: connecting is not a failure.
              isNoteError={retry === 'failed'}
              label={isDown ? `Reconnect to ${name}` : undefined}
              title={
                isDown
                  ? `${name} is not answering — ${machine.error}`
                  : isChecking
                    ? `Checking ${name}…`
                    : undefined
              }
              onClick={() => (isDown ? void retryMachine(machine.conn) : selectScope(key))}
            >
              {name}
            </MachineTab>
          );
        })}
      </MachineSwitcher>
    </div>
  );
  // Search uses the same visible machines as the switch. A failed machine cannot be chosen.
  const searchMachine =
    switcherMachines.length > 1
      ? {
          value: scope ?? '',
          options: switcherMachines.map((machine) => {
            const read = machineRead(machine);
            const note = read === 'down' ? 'Not answering' : read === 'reading' ? 'Connecting…' : null;
            const name = machineLabel(machine.conn);
            return {
              value: machineKey(machine.conn),
              label: note ? `${name} · ${note}` : name,
              disabled: read === 'down',
            };
          }),
          onChange: selectScope,
        }
      : null;
  // What the search came back with, on the line under its choices.
  const searchReport = searching && sessions !== null && (
    <div className="flex min-w-0 flex-wrap items-center gap-x-2 gap-y-1">
      {/* A filter is a FLEET question, and the count it came back with is the
          only proof it left this gateway. It is the one fact this row reports:
          totals were the same numbers the project headers below already carry.
          It counts the ROWS ON SCREEN, so it is spoken only once a needle has
          actually been asked: inside a pause the list is still the last answer,
          and before the first one there is nothing filtered to count. While the gateway
          holds more pages, it says how many of the scope's total those rows are. */}
      {searched && (
        <span className="whitespace-nowrap font-mono text-chip text-dialog-hint">
          {searchHasMore && searchTotal > searchCounts.matches
            ? `${searchCounts.matches} of ${searchTotal} matches`
            : `${searchCounts.matches} ${searchCounts.matches === 1 ? 'match' : 'matches'}`}
        </span>
      )}
      {/* A search is a fleet ROUND TRIP over a transcript store, not a filter
          over rows already here, so it has a DURATION and the row has to spend
          it saying so — the report was waiting with nothing on screen but a
          count that was really just "nothing yet". The same slot therefore
          reports PROGRESS while machines are still reading ("searching 1 of 3
          machines...") and the shipped tally the moment they have all answered;
          the count beside it grows as each one lands, because every machine
          paints the moment IT answers instead of behind the slowest. It is also
          what a PAUSE says: the field is ahead of the needle the list answers,
          and the honest word for that is the same one. */}
      {searchPending ? (
        <span
          aria-live="polite"
          className="whitespace-nowrap font-mono text-chip text-dialog-hint"
        >
          {searchAsked.length > 1
            ? `searching ${searchAnswered.size} of ${searchAsked.length} machines...`
            : 'searching...'}
        </span>
      ) : (
        <>
          {/* WHERE the query went, and only a fleet has an answer worth
              printing: "across 2 of 3 machines" is the proof it left this
              gateway. A solo user is told nothing they can act on. */}
          {inScope.length > 1 && (
            <span className="whitespace-nowrap font-mono text-chip text-dialog-hint">
              across {searchCounts.machines} of {inScope.length} machines
            </span>
          )}
          {/* A MACHINE THAT NEVER ANSWERED IS NOT A MACHINE THAT FOUND NOTHING,
              and only this row can tell the reader which one it was: the search
              covered less of the fleet than it was asked to, and every count
              beside this is short by that much. In failure ink, because it is
              the one part of the answer that did not arrive. */}
          {searchUnreached.size > 0 && (
            <span className="whitespace-nowrap font-mono text-chip text-err">
              {searchUnreached.size} {searchUnreached.size === 1 ? 'machine' : 'machines'}{' '}
              did not answer
            </span>
          )}
        </>
      )}
    </div>
  );
  // THE SEARCH'S OWN LIST. Before a query it lists the recent sessions, while machines
  // read their sessions or transcripts it says so, and once they all answered it says
  // what came back.
  const searchResults =
    sessions === null ? (
      <NavigatorSkeleton />
    ) : foundSections.every(({ groups }) => groups.length === 0) ? (
      <Text as="p" variant="description" aria-live="polite" className="px-4 py-6 text-center">
        {emptySearchStatus}
      </Text>
    ) : (
      <>
        <MachineSections
          isSearch
          sections={foundSections}
          searchScope={searchScope}
          context={foundContext}
          creation={projectCreation}
          projectActions={projectActions}
          note={(machine) => {
            const key = machineKey(machine.conn);
            // Saved rows are not an answer here either (see `MachineRead`): the dialog
            // waits on the gateway, not on whatever this device kept from last time.
            if (machineRead(machine) === 'reading') return 'Reading sessions...';
            if (searchUnreached.has(key)) return 'Could not reach this machine.';
            if (!searchAnswered.has(key))
              return searching ? 'Searching this machine...' : 'Reading this machine...';
            return searching ? 'No matches on this machine.' : 'No recent sessions on this machine.';
          }}
        />
        {/* More results load where the list stops, as the reader scrolls there. */}
        {(searchHasMore || searchPaging || searchPageError) && (
          <SearchPageEnd isPaging={searchPaging} hasFailed={searchPageError} onReach={loadMoreSearch} />
        )}
      </>
    );

  return (
    <section
      aria-label="Sessions"
      className={`relative flex h-full min-h-0 w-full flex-col pl-[env(safe-area-inset-left)] pr-[env(safe-area-inset-right)] pt-0 transition-[opacity,transform,translate,scale,rotate] duration-200 starting:translate-y-1 starting:opacity-0 motion-reduce:transition-none`}
    >
      {/* A pending share belongs to the whole fleet, not the selected machine. */}
      {share && (
        <div className="shrink-0 px-3 pt-3">
          <Alert
            variant="default"
            title="Sharing"
            dismiss={
              onDiscardShare ? { label: 'Discard the share', onClick: onDiscardShare } : undefined
            }
          >
            {shareSummary(share)} — pick a session, or start a new one
          </Alert>
        </div>
      )}
      {/* ON A PHONE THE CARD IS THE PAGE, AND IT DOES NOT BREATHE.
            It used to be `mx-3` with a full box and a height that followed its content,
            so every page of the pager resized the frame under the finger (page 74 has 1
            row) and the whole screen jumped; its two side rules also stole 12px of a
            390px glass for nothing. Full bleed, no vertical rules, and `h-full` keep the
            frame fixed while the rows scroll inside it. The final machine closes the list with
            one neutral 2px rule exactly where its content ends; machine identity stays in the
            switcher instead of becoming another frame around every section.
            At `sm` the card detaches from the viewport edges but still fills the
            available height. Its list owns overflow; the document never grows a second
            scrollbar or leaves an intrinsic-height strip above empty desktop paper. */}
      {/* AND IT IS NEVER A CARD ITSELF: it is the PAGE the project sheets stand on,
            on the glass exactly as on the desk. It keeps no frame — a container that
            holds objects with their own edges is not itself an object — and takes the
            derived page paper, one step under the sheet in either palette. THAT STEP
            IS WHAT A CORNER IS CUT OUT OF: for as long as this card carried the
            sheet's own paper on a phone, a round there would have cut paper out of
            the same paper, so the projects were square on the glass and sheets on the
            desk for no reason a reader could see. */}
      {/* Overlay the viewport edge so it stays visible while headers scroll underneath.
          Sharing the first header's pixel avoids a doubled rule or a layout shift. */}
      <div className="relative flex h-full min-h-0 flex-col overflow-hidden bg-page before:pointer-events-none before:absolute before:inset-x-0 before:top-0 before:z-20 before:border-t before:border-edge-strong sm:max-h-full">
        {/* The pull reports itself where the search door lives: it takes over the app bar
            until the finger releases, instead of inserting a new band above the list.

            IT HANGS IN THE APP'S OVERLAY LAYER, NOT IN THIS SCREEN. The band is pinned to
            the glass, which holds only while nothing above it is transformed — and the back
            swipe out of a session (`lib/edge-back`) drags this whole pane. A `fixed` element
            inside a transformed ancestor is pinned to THAT ancestor, so the band's resting
            place, one band height above the top, landed back on the glass under the app bar
            for the length of every stroke. */}
        {createPortal(<PullToSearchHint phase={pullPhase} ref={hintRef} />, overlayLayer().host)}
        {sessionExport.menu}
      {sessionImport.input}
        {/* The export toast hangs in the overlay layer too, so it shows above the session
            search, whose rows have the same export action. */}
        {notices.page &&
          createPortal(
            <div
              className={`pointer-events-none ${overlayLayer().position} top-[calc(0.75rem+env(safe-area-inset-top))] left-3 z-[60] flex w-[calc(100%-1.5rem)] max-w-sm flex-col`}
            >
              <NoticeToast notices={notices} />
            </div>,
            overlayLayer().host,
          )}
        {/* A create that failed has no button left to speak from once the order's own
            popover is gone, so the word lands on the paper the list is about to fill. */}
        {createError && (
          <div className="border-b border-edge bg-panel-2 px-3 py-2 sm:px-4">
            <Alert variant="destructive" dismiss={{ label: 'Dismiss message', onClick: () => setCreateError(null) }}>
              {createError.message}
            </Alert>
          </div>
        )}

        <div
          ref={listRef}
          className={`@container min-h-0 flex-1 touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain [overflow-anchor:auto] [scrollbar-color:color-mix(in_srgb,var(--dialog-hint)_12%,transparent)_transparent] ${showStrip ? 'pb-3' : 'pb-[calc(0.75rem+env(safe-area-inset-bottom))]'} ${isDesk ? '[scrollbar-width:none] [&::-webkit-scrollbar]:hidden' : '[scrollbar-gutter:stable]'}`}
        >
          {/* The caption over every project, with the plus that adds one. Above it, the
              one verb a person opens this list for: start a session, no menu in the way. */}
          {newSessionAtTop && newSessionRow}
          <SearchRow onPress={onSearch} />
          {/* Starred sessions stand over every project, under the verb that starts one. */}
          {sessions !== null && <PinnedSessions rows={pinned} context={rowContext} />}
          <div className="sticky top-0 z-20">
            <ProjectsHeader onFoldAll={(open) => setFoldAll({ open, at: Date.now() })}>
              {projectsVerb}
            </ProjectsHeader>
          </div>
          {sessions === null ? (
            <NavigatorSkeleton />
          ) : visible?.length === 0 && sections.every(({ groups }) => groups.length === 0) ? (
            // An empty project still renders its own header and New session action.
            <Text as="p" variant="description" className="px-4 py-6 text-center">No projects yet</Text>
          ) : (
            <MachineSections
              sections={sections}
              context={rowContext}
              creation={projectCreation}
              projectActions={projectActions}
              note={(machine) =>
                ({
                  reading: 'Reading sessions...',
                  // A machine this run could not reach has nothing to report about
                  // projects; its tile carries the reason and the retry.
                  down: 'This machine is not answering.',
                  settled: 'No projects on this machine yet.',
                })[machineRead(machine)]
              }
            />
          )}
        </div>

        {/* Only the WAIT is left here. The fraction moved into the filter band, which
            is where the filtering happens — printing "708 of 970" in a footer while
            the control that produced it said nothing was the same fact in the wrong
            place, and the third copy of it on the screen. */}
        {!newSessionAtTop && newSessionRow && (
          <div className="shrink-0 border-t border-edge-strong">{newSessionRow}</div>
        )}
        {fleetState === 'reading' && (
          <footer className="hidden items-center justify-end border-t border-edge-strong bg-panel-2 px-3 py-2 font-mono text-meta text-dialog-hint sm:flex sm:bg-page sm:px-4">
            <span>Reading sessions...</span>
          </footer>
        )}
      </div>
      {showStrip && (
        <div role="group" aria-label="Machine bar" className="relative z-10 flex min-h-13 shrink-0 flex-wrap items-center gap-x-2 gap-y-2 border-t border-edge-strong bg-panel-2 pt-2.5 pr-2 pb-[calc(0.625rem+env(safe-area-inset-bottom))] pl-4 mouse:pr-2.5">
          {machineSwitch}
          <div className="flex shrink-0 items-center gap-2">
            {/* Only when no button can speak for it: a create started from this row's
                own menu belongs to no project header. Every header-started create
                wears its word INSIDE the button that was pressed. */}
            {creating && creating.at === null && (
              <span aria-live="polite" className="font-mono text-chip text-dialog-hint">
                {creating.label}
              </span>
            )}
            {machineActions}
          </div>
        </div>
      )}

      {projectFolder && folderMachine && (
        <ProjectFolderSheet
          label={machineLabel(projectFolder.conn)}
          mode={projectFolder.project ? 'move' : 'add'}
          at={projectFolder.at}
          client={clientFor(projectFolder.conn)}
          // A move opens beside the project's own folder; an add, beside the current one.
          startAt={projectFolder.project?.root ?? machineProject(folderMachine)?.path ?? null}
          knownRoots={
            new Set(
              projectGroups(folderMachine.overview, folderMachine.sessions ?? [])
                .map((group) => group.root)
                .filter(Boolean),
            )
          }
          onCancel={() => setProjectFolder(null)}
          onChoose={async (root: string) => {
            const { conn, project } = projectFolder;
            if (project) await clientFor(conn).updateProject(project.projectId, { root });
            else await clientFor(conn).ensureProject(root);
            await load();
            setProjectFolder(null);
          }}
        />
      )}
      {isSearchOpen && (
        <SessionSearchDialog
          query={query}
          onQuery={onQuery}
          onClose={onCloseSearch}
          activeId={previewId}
          onMove={movePreview}
          onPick={openPreview}
          scope={<SessionSearchScopes scope={searchScope} machine={searchMachine} report={searchReport} />}
          results={
            <>
              {/* The open session's own hits stand first: the one search also finds in it. */}
              {openSession && searchNeedle && (
                <OpenSessionHits
                  client={clientFor(openSession.conn)}
                  sid={openSession.sid}
                  needle={searchNeedle}
                  onOpen={(target) => void onOpen(openSession.conn, openSession.sid, false, target)}
                />
              )}
              {searchResults}
            </>
          }
          messages={
            preview && (
              <SearchMessages
                title={sessionTitle(preview.session.title)}
                match={searching ? matches?.get(preview.session.id) ?? null : null}
                query={searching ? searchNeedle : ''}
                isSearching={searching && searchPending}
                recent={recent}
                onOpen={openPreviewMessage}
                className="min-h-0 flex-1"
              />
            )
          }
        />
      )}
    </section>
  );
}

/**
 * THE END OF THE SEARCH RESULTS, WHERE THE NEXT PAGE LOADS.
 *
 * Reported: the reader had to press "Load more results" under the last row to see more
 * matches. A mark now stands under the last row, and it asks for the next page once it
 * comes within half a pane of view. Each answered page arms it again, so a page too short
 * to fill the pane asks for the one after it. A page that failed waits for Try again:
 * asking again on its own would repeat the failure in a loop.
 */
function SearchPageEnd({ isPaging, hasFailed, onReach }: {
  /** A next page is on its way. */
  isPaging: boolean;
  /** The last page could not be read. */
  hasFailed: boolean;
  /** Ask every machine that has more results for its next page. */
  onReach: () => void;
}) {
  const markRef = useRef<HTMLDivElement>(null);
  const reach = useRef(onReach);
  useEffect(() => {
    reach.current = onReach;
  });
  const isArmed = !isPaging && !hasFailed;
  useEffect(() => {
    const mark = markRef.current;
    if (!isArmed || !mark || typeof IntersectionObserver === 'undefined') return;
    const observer = new IntersectionObserver(
      (entries) => {
        if (entries.some((entry) => entry.isIntersecting)) reach.current();
      },
      { root: scrollerOf(mark), rootMargin: '0px 0px 50% 0px' },
    );
    observer.observe(mark);
    return () => observer.disconnect();
  }, [isArmed]);
  return (
    <div className="px-3 pb-3 sm:px-4">
      <div ref={markRef} aria-hidden="true" className="h-px" />
      {isPaging && <LoadMore aria-label="Loading more results">Loading more results…</LoadMore>}
      {hasFailed && (
        <>
          <LoadMore aria-label="Try loading more results again" variant="destructive" onClick={onReach}>
            Try again
          </LoadMore>
          <Text as="p" variant="description" ink="inherit" role="status" className="mt-1 text-center text-err">
            Could not load more results.
          </Text>
        </>
      )}
    </div>
  );
}

/** The nearest ancestor that scrolls `node`, or `null` when the page itself scrolls. */
function scrollerOf(node: HTMLElement): HTMLElement | null {
  for (let at = node.parentElement; at; at = at.parentElement) {
    if (/auto|scroll/.test(getComputedStyle(at).overflowY)) return at;
  }
  return null;
}

type MachineSection = {
  machine: FleetMachine;
  reading: ProjectGroupReading;
  groups: ProjectGroupView[];
  searchSessions?: Session[];
};

/**
 * One named section per machine: its projects, or the note that stands in for them.
 * The session list and the search dialog both stand their rows on it.
 */
function MachineSections({
  isSearch = false,
  sections,
  context,
  creation,
  projectActions,
  searchScope,
  note,
}: {
  isSearch?: boolean;
  sections: MachineSection[];
  context: SessionRowsContext;
  creation: ProjectCreation;
  /** A project's own verbs: rename, change folder, delete. */
  projectActions?: ProjectActions;
  searchScope?: SearchScope;
  /** What a machine with no project to show says instead. */
  note: (machine: FleetMachine) => string;
}) {
  // One machine holds the project selection at a time; its roots follow the list order.
  const [picks, setPicks] = useState<{ machine: string; roots: string[] } | null>(null);
  const pickAnchor = useRef<string | null>(null);
  const pickings = new Map(
    sections.map(({ machine, groups }): [string, ProjectPicking] => {
      const key = machineKey(machine.conn);
      return [
        key,
        {
          roots:
            picks?.machine === key
              ? groups.filter((group) => picks.roots.includes(group.root)).map((group) => group.root)
              : [],
          groups,
          setRoots: (roots) => setPicks(roots.length > 0 ? { machine: key, roots } : null),
          readAnchor: () => pickAnchor.current,
          setAnchor: (root) => { pickAnchor.current = root; },
        },
      ];
    }),
  );
  return (
    <div>
      {sections.map(({ machine, groups, reading, searchSessions }, sectionIndex) => {
        const key = machineKey(machine.conn);
        return (
          <section key={key} aria-label={`${machineLabel(machine.conn)} ${isSearch ? 'search results' : 'projects'}`}>
            {/* Every machine keeps its own named panel and landmark, even when it
              is the only one in the fleet: the landmark is a NAME, not ink. */}
            {/* Reported (paraphrased: bin that rail on the left): a machine's
              hue used to run 2px down everything it owned and close it with a
              rule, and with three machines paired that stripe was the full
              height of the glass. The reader picks a machine in the switch
              above this list, not by comparing rows 800px apart, so where one
              computer ends is the trough this gap opens and the name its
              landmark carries — the first project of the second machine can
              still never read as the fifth project of the first. */}
            {sectionIndex > 0 && <MachineGap />}
            {/* The active tab directly above the card already names this machine, so
              the list has no second selected/unselected presentation to maintain. */}
            {groups.length === 0 ? (
              <Text as="p" variant="description" className="px-3 py-4 text-center sm:px-4">{note(machine)}</Text>
            ) : isSearch && searchScope ? (
              <SearchSessionRows conn={machine.conn}
                sessions={searchSessions ?? []} context={context} scope={searchScope} />
            ) : (
              groups.map((group, groupIndex) => (
                // Nothing separates two projects: the band that opens the next
                // one brings its own paper and its own rule in over the name.
                <ProjectGroup
                  key={`${key}\u0000${group.root}`}
                  group={group}
                  machine={machine}
                  context={context}
                  reading={reading}
                  creation={creation}
                  projectActions={projectActions}
                  picking={pickings.get(key)}
                  // The order already put the machine's live work on top; the
                  // project it lands on is the one that opens by itself.
                  initiallyOpen={groupIndex === 0}
                />
              ))
            )}
          </section>
        );
      })}
    </div>
  );
}

/** How many rows one purge walk asks for at a time — a read nobody is watching. */
const PURGE_WALK = 200;

/**
 * Walk gateway project pages to collect the complete session ID set for purge.
 * Archived sessions are included: the project overview counts them, so a purge
 * that keeps them leaves the project in place.
 */
async function projectSessionIds(api: GatewayClient, root: string): Promise<string[]> {
  const pins: ProjectWindows = new Map();
  const ids: string[] = [];
  let after = '';
  for (;;) {
    const page = await api.listProjectPage(root, PURGE_WALK, after, pins, undefined, false, 'include');
    for (const session of page.rows) ids.push(session.id);
    if (!page.nextCursor || page.rows.length === 0 || ids.length >= page.total) break;
    after = page.nextCursor;
  }
  return ids;
}

// How long the row's disclosure takes to open or close. It is duplicated by the
// `duration-200` utilities below on purpose: the class drives the paint, this
// number only decides when the panel may leave the tree.
function sessionViewFingerprint(session: Session): string {
  return JSON.stringify([
    session.id,
    session.title,
    session.status,
    session.live,
    session.current_turn_id,
    session.is_awaiting_input,
    session.awaiting_input_count,
    session.turn_count,
    session.answer_count,
    session.is_unread,
    session.unread_answers,
    session.was_interrupted,
    session.was_failed,
    session.modified_at,
    session.created_at,
    session.project_id,
    session.project_name,
    session.project_position,
    session.root,
  ]);
}

function reconcileSessions(current: Session[] | null, incoming: Session[]): Session[] {
  if (!current) return incoming;
  const previousById = new Map(current.map((session) => [session.id, session]));
  const next = incoming.map((session) => {
    const previous = previousById.get(session.id);
    return previous && sessionViewFingerprint(previous) === sessionViewFingerprint(session)
      ? previous
      : session;
  });
  return current.length === next.length &&
    current.every((session, index) => session === next[index])
    ? current
    : next;
}
