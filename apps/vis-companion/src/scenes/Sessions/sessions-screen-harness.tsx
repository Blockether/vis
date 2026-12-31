// Mounting the SESSIONS screen, so its tests can look at the list.
//
// This screen builds its own `GatewayClient` per paired machine (`clientFor`),
// so the seam a test can hold is `fetch`: every machine here is a fake gateway
// answering the two reads the list makes, and every request it receives is
// recorded. Each mount gets its own gateway ORIGIN because the client cache and
// its snapshots are keyed by URL — reusing one would let a previous test's rows
// paint the next test's first frame.
import { render } from '@testing-library/react';

import { projectPath, sessionIsArchived, sessionIsLive, sessionWasStopped } from '@/lib/fleet';
import { SessionsScreen } from './SessionsScreen';
import type { ProjectOverview, Session, Space, SpacePage } from '@/lib/wire.generated';
import type { GatewayConn } from '@/lib/types';
import type { SessionSubscriptionHub } from '@/lib/subscriptions';
import { answerTo, gatewayCall, sessionMatch, type Answers, type GatewayCall } from '@/test-gateway';
import type { SharedPayload } from '@/lib/share-intake';
import { projectTally, spaceRow, sessionRow } from '@/test-wire';

export interface MachineFixture {
  /** Shown as the machine's name; the URL is assigned by the harness. */
  label?: string;
  sessions?: Session[];
  /** The first N session creates fail, as a create whose answer never arrives does. */
  failCreates?: number;
  /** This gateway is not answering — every read rejects, as an offline one does. */
  down?: boolean;
  /**
   * A `down` gateway that comes back on the SECOND read it receives, so a test can
   * watch a retry wake a machine instead of only watching it fail.
   */
  heals?: boolean;
  /**
   * A `down` gateway that BLACKHOLES the reads after the first one: they are
   * accepted and never answered, the way a closed laptop takes a socket without
   * refusing it. The read ends only when the caller cancels it, so a test can watch
   * a press give up on its own deadline instead of on a transport error.
   */
  hangs?: boolean;
  /**
   * The reads that DROP — 1-based, counted per gateway across relaunches like `heals`.
   * A machine that answers, loses one read to a radio handover and answers again is a
   * blip (`[2]`); one that keeps refusing from there is really gone (`[2, 3]`).
   */
  drops?: number[];
  /** Answers its list reads, but never answers a search. */
  searchHangs?: boolean;
  /**
   * Answers its FIRST list read and holds every one after it until `releasePages`,
   * the way a machine whose deeper pages are slower than its head window is.
   */
  holdsPages?: boolean;
  /**
   * Answers the first project read, then holds every deeper one until `releasePages`,
   * like a slow link behind the project head.
   */
  holdsDeeperPages?: boolean;
  /**
   * Answers NOTHING until `releasePages`: its reads are accepted and held, the way a
   * paired machine that is slow to speak keeps its whole section off the glass while
   * the machines beside it paint.
   */
  holdsList?: boolean;
  /** Persisted projects, including roots that do not have a session yet. */
  projects?: ProjectOverview['projects'][number][];
  /** Gateway-owned bands, whose rows ride beside a project page. */
  spaces?: Space[];
  /** Answers by route name. A function that returns undefined leaves the usual answer. */
  routes?: Answers;
}

let origins = 0;
let created = 0;
// Reads per GATEWAY, so `heals` and `hangs` can answer the read they were given — and
// keep counting across a relaunch that mounts the same machines again (`at`), which is
// the only way to watch what this device REMEMBERED about a machine outlive the screen.
const reads = new Map<string, number>();

/** A read nobody answers: it ends when — and only when — the caller aborts it. */
const blackhole = (signal?: AbortSignal | null) =>
  new Promise<Response>((_resolve, reject) => {
    signal?.addEventListener('abort', () => reject(new DOMException('Aborted', 'AbortError')), {
      once: true,
    });
  });

/** A session row, filled in enough for the list to group and sort it. */
export function listSession(overrides: Partial<Session> = {}): Session {
  return sessionRow({
    title: 'A session',
    turn_count: 1,
    modified_at: Date.parse('2024-05-01T10:00:00Z'),
    root: '/Users/dev/project',
    ...overrides,
  });
}

/** Bands of the list order the GATEWAY owns, best first (`state/session-ranking`). */
const FAVORITE_BAND = 0;
const DIRTY_BAND = 1;
const REST_BAND = 2;

function bandOf(row: Session, dirty: ReadonlySet<string>): number {
  if (typeof row.favorite_rank === 'number') return FAVORITE_BAND;
  return dirty.has(row.id) ? DIRTY_BAND : REST_BAND;
}

/** Where a row sits inside its band: the rank it was starred with, else its recency. */
function sortKey(row: Session, band: number): number {
  if (band === FAVORITE_BAND) return row.favorite_rank ?? 0;
  return -(row.modified_at ?? row.created_at);
}

/**
 * The order the gateway ANSWERS: starred rows first, by the rank they were
 * starred with, then the rows this device said were holding unsent words
 * (`dirty=`), then everything else in the order the fixture lists them.
 *
 * No client bands anything for itself any more, so a test that expects a star or
 * an unsent draft to move a row is testing THIS — the same arithmetic
 * `state/session-ranking` does, over a fixture instead of a store.
 */
export function rankSessions(rows: Session[], dirty: ReadonlySet<string>): Session[] {
  return rows
    .map((row, index) => ({ row, index, band: bandOf(row, dirty) }))
    .sort((a, b) => {
      if (a.band !== b.band) return a.band - b.band;
      if (a.band === FAVORITE_BAND) {
        const keys = sortKey(a.row, a.band) - sortKey(b.row, b.band);
        if (keys !== 0) return keys;
      }
      return a.index - b.index;
    })
    .map((entry) => entry.row);
}

/**
 * The cursor that NAMES a row, in the gateway's own form: `<band>:<sort-key>:<id>`
 * (`state/->session-cursor`). A window is asked for with the cursor of the last
 * row a client holds, never with an offset.
 */
function listCursor(row: Session, dirty: ReadonlySet<string>, recent = false): string {
  const band = recent ? FAVORITE_BAND : bandOf(row, dirty);
  return `${band}:${sortKey(row, recent ? REST_BAND : band)}:${row.id}`;
}

/**
 * The stable totals the real gateway carries beside its session-list head. NEW is the
 * verdict each row is served with (`is_unread`), over every row, as the gateway's
 * watermarks decide it for the whole store. STOPPED is the part of NEW whose newest
 * turn stopped.
 */
function overviewFor(rows: Session[], saved: ProjectOverview['projects'][number][] = []) {
  const byRoot = new Map<string, Session[]>();
  for (const row of rows)
    byRoot.set(projectPath(row), [...(byRoot.get(projectPath(row)) ?? []), row]);
  const known = new Map(saved.map((project) => [project.root, project]));
  const roots = [...new Set([...known.keys(), ...byRoot.keys()])];
  const projects = roots.map((root) => {
    const group = byRoot.get(root) ?? [];
    const project = known.get(root);
    return {
      root,
      project_id: project?.project_id ?? null,
      name: project?.name ?? '',
      session_count: group.length,
      live_count: group.filter(sessionIsLive).length,
      awaiting_count: group.filter((row) => row.is_awaiting_input === true).length,
      unread_count: group.filter((row) => row.is_unread === true).length,
      stopped_count: group.filter((row) => row.is_unread === true && sessionWasStopped(row)).length,
      last_activity_ms: project?.last_activity_ms ?? 0,
    };
  });
  return {
    projects,
    project_count: projects.length,
    session_count: rows.length,
    live_count: rows.filter(sessionIsLive).length,
    awaiting_count: rows.filter((row) => row.is_awaiting_input === true).length,
    unread_count: rows.filter((row) => row.is_unread === true).length,
    stopped_count: rows.filter((row) => row.is_unread === true && sessionWasStopped(row)).length,
  };
}
/** One page of the wall of Spaces, as `/v1/spaces` and the first page of a project answer it. */
function wallPage(spaces: Space[], rows: Session[], limit = spaces.length, offset = 0): SpacePage {
  const counted = spaces.map((group) => ({
    ...group,
    session_count: rows.filter((row) => row.space_ids?.includes(group.id)).length,
  }));
  return {
    spaces: counted.slice(offset, offset + limit),
    total: counted.length,
    session_total: counted.reduce((total, group) => total + group.session_count, 0),
    limit,
    offset,
    has_more: offset + limit < counted.length,
  };
}

/**
 * The WINDOW a `/v1/sessions` read answers, and there is one of it: the gateway's
 * own order, narrowed to ONE project by `root=` before it is cut, then cut by
 * `limit=` at the row `after=` names (`state/list-sessions-page`). Both harnesses
 * answer with this, because a page a client is served is the gateway's arithmetic
 * and a fake that cut it a second way would prove the app against a list nobody
 * runs.
 */
export function sessionsWindow(
  rows: Session[],
  query: GatewayCall['query'] = {},
  projects: ProjectOverview['projects'][number][] = [],
  spaces: Space[] = [],
) {
  // The device sends the ONE fact this gateway cannot know: which of its sessions
  // are holding words typed here. Everything else about the order is answered.
  const dirty = new Set((query.dirty ?? '').split(',').filter((id) => id !== ''));
  // WHICH SIDE OF THE ARCHIVE this read asks for (`archived=`): a list leaves out the rows
  // a human put away, a reveal reads ONLY those, and `include` answers the whole project.
  const view = query.archived ?? 'exclude';
  const standing =
    view === 'include' ? rows : rows.filter((row) => sessionIsArchived(row) === (view === 'only'));
  const recent = query.order === 'recent';
  // Recency still keeps the starred band first, as `state/session-ranking` does.
  const recentBand = (row: Session) => (typeof row.favorite_rank === 'number' ? FAVORITE_BAND : REST_BAND);
  const ranked = recent
    ? [...standing].sort((a, b) => {
      const band = recentBand(a) - recentBand(b);
      const recency = sortKey(a, recentBand(a)) - sortKey(b, recentBand(b));
      return band || recency || (a.id === b.id ? 0 : a.id < b.id ? -1 : 1);
    })
    : rankSessions(standing, dirty);
  const root = query.root;
  const inProject = query.project_id !== undefined
    ? ranked.filter((row) => (row.project_id ?? '') === query.project_id)
    : root ? ranked.filter((row) => projectPath(row) === root) : ranked;
  const aside = query.spaces === 'aside';
  const offset = Number(query.space_offset ?? 0);
  const count = Number(query.space_limit ?? spaces.length);
  const bandIds = new Set(spaces.slice(offset, offset + count).map((group) => group.id));
  const listed = aside ? inProject.filter((row) => !row.space_ids?.length) : inProject;
  // A project asks for no shelf rows: only the Spaces of the machine paint them.
  const spaceSessions = aside && query.shelf_limit !== '0'
    ? inProject.filter((row) => row.space_ids?.some((id) => bandIds.has(id))) : [];
  // A real gateway answers a WINDOW, and a machine with more history than one page
  // makes the client come back for the rest — which is what paints a second
  // machine's rows a beat after the first machine's. The window is a KEYSET:
  // `after` is the cursor of the last row the client holds, so the page after it is
  // the same page however much the fleet moved meanwhile.
  const limit = Number(query.limit ?? listed.length);
  const after = query.after;
  const from = after ? listed.findIndex((row) => listCursor(row, dirty, recent) === after) + 1 : 0;
  const window = after && from === 0 ? [] : listed.slice(from, from + (limit || listed.length));
  const last = window[window.length - 1];
  const hasMore = from + window.length < listed.length;
  return {
    sessions: window,
    total: listed.length,
    has_more: hasMore,
    next_cursor: hasMore && last ? listCursor(last, dirty, recent) : null,
    // The real gateway answers parked runs BESIDE every window it cuts, complete
    // however deep they sit and narrowed to the same project as the listing; the
    // stable project totals ride only beside the head.
    awaiting: inProject.filter((session) => session.is_awaiting_input === true),
    ...(aside ? { space_sessions: spaceSessions } : {}),
    ...(aside && !after ? { space_page: wallPage(spaces, rows, count, offset) } : {}),
    ...(after || root || aside ? {} : { overview: overviewFor(ranked, projects) }),
    // The head of the fleet carries the live Spaces, as the gateway's does.
    ...(after || root || aside || view !== 'exclude' ? {} : {
      spaces: spaces.filter((group) => group.archived_at == null),
    }),
  };
}

/**
 * The gateway's session search (`state/search-sessions`) over one machine's rows, as
 * `GET /v1/sessions/actions/search` answers it: a blank `q` answers every row as the
 * RECENTS, in the order the test gave them; a query answers the rows whose TITLE holds
 * it, as title matches. A test names transcript hits, with their `match`, through its
 * machine's `routes`.
 */
export function searchAnswer(rows: Session[], asked: GatewayCall['query'] = {}) {
  const query = asked.q?.trim() ?? '';
  const needle = query.toLowerCase();
  const projectId = asked.project_id;
  const root = asked.root;
  const spaceIds = 'space_ids' in asked
    ? new Set((asked.space_ids ?? '').split(',').filter(Boolean)) : null;
  const scoped = rows.filter((row) =>
    (projectId === undefined || row.project_id === projectId) &&
    (root === undefined || (root === '' ? !row.project_id && !projectPath(row) : projectPath(row) === root)) &&
    (spaceIds === null || row.space_ids?.some((id) => spaceIds.has(id))));
  const matched = needle
    ? scoped.filter((row) => (row.title ?? '').toLowerCase().includes(needle))
      .map((row) => ({ ...row, match: sessionMatch({ is_in_title: true }) }))
    : scoped;
  const limit = Number(asked.limit ?? 50);
  const offset = Number(asked.after ?? 0);
  const sessions = matched.slice(offset, offset + limit);
  const hasMore = offset + sessions.length < matched.length;
  return {
    query, sessions, total: matched.length,
    next_cursor: hasMore ? String(offset + sessions.length) : null, has_more: hasMore,
  };
}

/** The reads of the whole list. A read with `root` is one project's own page. */
export const windowReads = (requests: GatewayCall[]) =>
  requests.filter(({ route, query }) => route === 'listSessions' && !('root' in query || 'project_id' in query));

/** The reads of a project's own page. */
export const pageReads = (requests: GatewayCall[]) =>
  requests.filter(({ route, query }) => route === 'listSessions' && ('root' in query || 'project_id' in query));

export function renderSessionsScreen({
  machines = [{}] as MachineFixture[],
  query = '',
  onQuery = () => {},
  onOpen = () => {},
  onUnreachable,
  isVisible = true,
  onSearch = () => {},
  isSearchOpen = query !== '',
  onCloseSearch = () => {},
  at,
  share = null,
  onDiscardShare,
  openSession = null,
  subscriptions = null,
}: {
  machines?: MachineFixture[];
  query?: string;
  onQuery?: (next: string) => void;
  onOpen?: (conn: GatewayConn, sid: string, fresh?: boolean) => void;
  onUnreachable?: (message: string | null) => void;
  /** Mounted but off the glass, the way the shell parks it behind a session. */
  isVisible?: boolean;
  /** The door to the search dialog, or `null` when that dialog is already open. */
  onSearch?: (() => void) | null;
  /** Whether the search dialog stands open. A query opens it by default. */
  isSearchOpen?: boolean;
  /** The dialog asked to close; `closeSearch` is what the shell then does. */
  onCloseSearch?: () => void;
  /**
   * Mount these very machines again, instead of minting fresh ones. A relaunch
   * builds the list from nothing while what the app SAVED is still there, and that
   * is the only way to watch a preference outlive the screen that set it.
   */
  at?: GatewayConn[];
  /** A payload the share sheet parked, waiting for the human to pick a session. */
  share?: SharedPayload | null;
  onDiscardShare?: () => void;
  /** A transcript opened beside the list, including one just forked there. */
  openSession?: { conn: GatewayConn; sid: string; fresh?: boolean } | null;
  /**
   * The hub whose fleet stream this list runs on. `null` is a list with no push
   * channel at all — the cadence every other test here was written against.
   */
  subscriptions?: SessionSubscriptionHub | null;
} = {}) {
  const requests: GatewayCall[] = [];
  const conns: GatewayConn[] =
    at ??
    machines.map((machine, index) => ({
      url: `http://gateway-${++origins}.example.com`,
      token: 't',
      label: machine.label ?? `machine-${index + 1}`,
    }));
  // Each mount gets its OWN copy of the fixture rows. A PATCH lands on the gateway's
  // own row — that is where a star lives — so one test's star must never leak into
  // the next through a shared fixture.
  const byOrigin = new Map(
    conns.map((conn, index) => [
      new URL(conn.url).origin,
      {
        ...machines[index],
        sessions: machines[index].sessions?.map((row) => ({ ...row })),
        spaces: machines[index].spaces?.slice(),
      },
    ]),
  );

  const answer = (body: unknown) =>
    body instanceof Response ? body : new Response(JSON.stringify(body), {
      status: 200,
      headers: { 'Content-Type': 'application/json', ETag: `"${origins}"` },
    });

  // A list read that a test can hold open, so it can watch what does NOT wait for
  // the fleet to drain (a create opens its session while the rows are still in
  // flight). Held reads resolve normally the moment `releaseList` runs.
  let held: Promise<void> | null = null;
  // A machine that trickles: its reads are accepted and answered only when the test
  // says so, so a section or a later page lands at a moment of its choosing. Released
  // for good — a machine that has spoken is not made slow again by the next poll.
  let heldPages: Promise<void> | null = null;
  let pagesReleased = false;
  let releasePagesFn: (() => void) | null = null;
  // List reads per machine, so `holdsPages` can answer the first and hold the rest.
  const listReads = new Map<MachineFixture, number>();
  // The first page limit each machine was asked for; a larger one reads deeper.
  const firstLimits = new Map<MachineFixture, number>();
  const isDeeper = (machine: MachineFixture, query: GatewayCall['query']): boolean => {
    const limit = Number(query.limit ?? 0);
    const first = firstLimits.get(machine) ?? limit;
    firstLimits.set(machine, first);
    return 'after' in query || limit > first;
  };
  let release: (() => void) | null = null;

  const previousFetch = globalThis.fetch;
  globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
    // An aborted read never reaches the gateway, even if it resumes after remount.
    init?.signal?.throwIfAborted();
    const call = gatewayCall(input, init);
    const { query, route } = call;
    const machine = byOrigin.get(call.origin);
    requests.push(call);
    if (!machine) return answer({});
    // Kept as an explicit fixture seam for endpoint-specific tests. The screen itself
    // receives these same totals on the session-list head below.
    if (route === 'projectsOverview') {
      if (machine.down || machine.hangs) throw new TypeError('Failed to fetch');
      return answer(await answerTo(machine.routes, call) ?? overviewFor(machine.sessions ?? [], machine.projects));
    }
    // A project's page is a read of ITS OWN (`GatewayClient.listProjectPage`) and it
    // rides on whatever the machine is doing. What a fixture COUNTS is the fleet read
    // the poll makes, so `drops`, `hangs` and `heals` still name the reads they were
    // written for.
    const isPage = 'root' in query || 'project_id' in query;
    const seen = (reads.get(call.origin) ?? 0) + (isPage ? 0 : 1);
    if (!isPage) reads.set(call.origin, seen);
    if (machine.hangs && seen > 1) return blackhole(init?.signal);
    if (machine.drops?.includes(seen)) throw new TypeError('Failed to fetch');
    // Alive to the list, dark to the search: the machine whose transcripts nobody is
    // reading answers everything else, so its darkness is something only a search can
    // discover — and something the next search has to remember.
    if (machine.searchHangs && route === 'searchSessions')
      return blackhole(init?.signal);
    if (machine.down && !(machine.heals && seen > 1)) throw new TypeError('Failed to fetch');
    const given = route && machine.routes?.[route] !== undefined ? await answerTo(machine.routes, call) : undefined;
    if (given !== undefined) return answer(given);
    if (route === 'listProjectCatalog') {
      return answer({ projects: (machine.projects ?? []).map((project) => ({
        id: project.project_id, name: project.name, root: project.root,
      })) });
    }
    if (route === 'ensureProject') {
      const body = (call.body ?? {}) as Record<string, unknown>;
      const root = typeof body.root === 'string' ? body.root : '';
      let project = machine.projects?.find((entry) => entry.root === root);
      if (!project) {
        project = projectTally({ root, project_id: `project-${++created}`, name: '' });
        machine.projects = [...(machine.projects ?? []), project];
      }
      return answer({ id: project.project_id });
    }
    // The bulk archive (#387). It archives the active
    // rows of the scope and answers a running row under `working`; a dry run changes nothing.
    if (route === 'archiveSessions') {
      const body = (call.body ?? {}) as {
        root?: string;
        ids?: string[];
        loose?: boolean;
        dry_run?: boolean;
      };
      const rows = machine.sessions ?? [];
      const ids = body.ids && new Set(body.ids);
      const named = rows.filter(
        (row) =>
          row.archived_at == null &&
          (ids ? ids.has(row.id) : row.root === body.root) &&
          !(body.loose && row.space_ids?.length),
      );
      const working = named.filter((row) => row.status === 'running').map((row) => row.id);
      const archived = named.filter((row) => row.status !== 'running').map((row) => row.id);
      if (!body.dry_run) {
        const archivedIds = new Set(archived);
        for (const [index, row] of rows.entries())
          if (archivedIds.has(row.id)) rows[index] = { ...row, archived_at: Date.now() };
      }
      return answer({ archived, working, dry_run: Boolean(body.dry_run) });
    }
    // The gateway OWNS what this changes: it applies the
    // star (the rename, the archive) to its own row, echoes the row back, and every
    // later list read from this machine tells the same story.
    if (route === 'updateSession') {
      const rows = machine.sessions ?? [];
      const index = rows.findIndex((row) => row.id === call.params.sid);
      if (index < 0) return answer({});
      const body = (call.body ?? {}) as Record<string, unknown>;
      const ranks = rows
        .map((row) => (typeof row.favorite_rank === 'number' ? row.favorite_rank : 0))
        .concat(0);
      const row = { ...rows[index] };
      if ('is_favorite' in body)
        row.favorite_rank = body.is_favorite ? Math.max(...ranks) + 1 : null;
      if (typeof body.title === 'string') row.title = body.title;
      if (typeof body.archived === 'boolean') row.archived_at = body.archived ? Date.now() : null;
      rows[index] = row;
      return answer(row);
    }
    if (route === 'createSpace') {
      const body = (call.body ?? {}) as { name?: string };
      const group = spaceRow({ id: `space-${++created}`, name: body.name ?? '' });
      machine.spaces = [...(machine.spaces ?? []), group];
      return answer(group);
    }
    if (route === 'updateSpace') {
      const spaces = machine.spaces ?? [];
      const index = spaces.findIndex(({ id }) => id === call.params.gid);
      if (index < 0) return answer(new Response(null, { status: 404 }));
      const change = call.body as { name?: string };
      spaces[index] = { ...spaces[index], ...change };
      return answer(spaces[index]);
    }
    if (route === 'addSessionToSpace' || route === 'removeSessionFromSpace') {
      const rows = machine.sessions ?? [];
      const index = rows.findIndex(({ id }) => id === call.params.sid);
      if (index < 0 || !machine.spaces?.some(({ id }) => id === call.params.gid))
        return answer(new Response(null, { status: 404 }));
      const spaceIds = new Set(rows[index].space_ids);
      if (route === 'addSessionToSpace') spaceIds.add(call.params.gid);
      else spaceIds.delete(call.params.gid);
      rows[index] = { ...rows[index], space_ids: [...spaceIds] };
      return answer(rows[index]);
    }
    if (route === 'listSpaces' && machine.spaces) {
      const limit = Number(query.limit ?? machine.spaces.length);
      return answer(wallPage(machine.spaces, machine.sessions ?? [], limit, Number(query.offset ?? 0)));
    }
    // The create answers a session with an id, the way the gateway's 201 does:
    // without one the screen has nothing to open.
    if (route === 'createSession') {
      if ((machine.failCreates ?? 0) > 0) {
        machine.failCreates = (machine.failCreates ?? 0) - 1;
        throw new TypeError('Failed to fetch');
      }
      return answer({
        id: `created-${++created}`, channel: 'web', title: null,
        ...(query.include === 'model' && { model_settings: { model: null, default: null } }),
      });
    }
    if (route === 'listSessions') {
      if (held) await held;
      const reads = (listReads.get(machine) ?? 0) + 1;
      listReads.set(machine, reads);
      if (
        !pagesReleased &&
        (machine.holdsList ||
          (machine.holdsPages && reads > 1) ||
          (machine.holdsDeeperPages && isPage && isDeeper(machine, query)))
      ) {
        if (!heldPages)
          heldPages = new Promise<void>((resolve) => {
            releasePagesFn = resolve;
          });
        await heldPages;
      }
      return answer(sessionsWindow(machine.sessions ?? [], query, machine.projects, machine.spaces));
    }
    if (route === 'searchSessions') return answer(searchAnswer(machine.sessions ?? [], query));
    if (route === 'transcript') return answer({ turns: [], total: 0, offset: 0, has_more: false });
    return answer({});
  }) as typeof fetch;

  let shownQuery = query;
  let shownConns = conns;
  let shownVisible = isVisible;
  let shownOpenSession = openSession;
  let shownSearchOpen = isSearchOpen;
  const screen = (next: string, visible: boolean) => (
    <SessionsScreen
      conns={shownConns}
      isVisible={visible}
      query={next}
      onQuery={onQuery}
      subscriptions={subscriptions}
      onOpen={onOpen}
      openSession={shownOpenSession}
      onUnreachable={onUnreachable}
      onSearch={onSearch}
      isSearchOpen={shownSearchOpen}
      onCloseSearch={onCloseSearch}
      share={share}
      onDiscardShare={onDiscardShare}
    />
  );
  const view = render(screen(query, isVisible));

  return {
    ...view,
    conns,
    requests,
    /** Suspend every further list read until `releaseList`. */
    holdList() {
      held = new Promise<void>((resolve) => {
        release = resolve;
      });
    },
    /** Let every held read answer, and every read after them. */
    releasePages() {
      pagesReleased = true;
      releasePagesFn?.();
      heldPages = null;
      releasePagesFn = null;
    },
    releaseList() {
      held = null;
      release?.();
      release = null;
    },
    /**
     * The gateway's own rows change under the reader: a turn landing on another
     * machine, a session created elsewhere. Every later read from that machine
     * answers these, so the next poll is real news.
     */
    setRows(index: number, rows: Session[]) {
      const machine = byOrigin.get(new URL(conns[index].url).origin);
      if (machine) machine.sessions = rows.map((row) => ({ ...row }));
    },
    /** Gateway-owned spaces change without changing the session head window. */
    setSpaces(index: number, spaces: Space[]) {
      const machine = byOrigin.get(new URL(conns[index].url).origin);
      if (machine) machine.spaces = spaces.map((group) => ({ ...group }));
    },
    /**
     * The PAIRED LIST changes under the screen: the app learns a machine's durable
     * id or the addresses it also answers on, and saves that beside the same URL.
     */
    setConns(next: GatewayConn[]) {
      shownConns = next;
      view.rerender(screen(shownQuery, shownVisible));
    },
    /**
     * Type into the search dialog's field, the way the reader does. A query opens the
     * dialog: it is the only place one is typed.
     */
    setQuery(next: string) {
      shownQuery = next;
      if (next) shownSearchOpen = true;
      view.rerender(screen(next, shownVisible));
    },
    /** Open the search dialog with an empty field, the way the app bar's glass does. */
    openSearch() {
      shownSearchOpen = true;
      view.rerender(screen(shownQuery, shownVisible));
    },
    /** Close the search dialog the way the shell does: the query goes with it. */
    closeSearch() {
      shownSearchOpen = false;
      shownQuery = '';
      view.rerender(screen('', shownVisible));
    },
    /** Park the list behind a session, or bring it back — mounted either way. */
    setVisible(next: boolean) {
      shownVisible = next;
      view.rerender(screen(shownQuery, next));
    },
    /** Open a transcript beside the list, including a session forked on this device. */
    setOpenSession(next: { conn: GatewayConn; sid: string; fresh?: boolean } | null) {
      shownOpenSession = next;
      view.rerender(screen(shownQuery, shownVisible));
    },
    /** Put the real `fetch` back; every test that mounts must call this. */
    restore() {
      globalThis.fetch = previousFetch;
    },
  };
}
