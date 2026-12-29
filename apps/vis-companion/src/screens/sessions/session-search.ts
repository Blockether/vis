import { hidesSession, useRemovals } from './background-delete';
import { searchTerms } from '../../lib/search-highlight';
import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { draftSearchText } from '../../components/session-labels';
import { searchSelection, useOpenSessionHits } from '../../components/use-open-session-hits';
import { useSessionSearchScope } from './SessionSearchScopes';
import { clientFor, type SessionMatch, type SessionMatchHit, type GatewayClient } from '../../lib/gateway';
import type { Session } from '../../lib/wire.generated';
import type { GatewayConn } from '../../lib/types';
import { draftMessageKey } from '../../lib/draft-messages';
import { isFavorite } from '../../lib/favorites';
import {
  machineKey,
  searchFanout,
  searchTally,
  sessionOrder,
  sessionIsArchived,
  sessionRowKey,
  type FleetMachine,
} from '../../lib/fleet';
import type { useFleet } from './fleet-state';
import type { ListedSessions, Props } from '../SessionsScreen';
import type { useSessionCommands } from './session-actions';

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

// The sidebar loads pins even beyond its page. Only the rows through the
// oldest unpinned session are known to be consecutive in recent order.
function loadedRecents(sessions: Session[]) {
  const ordered = sessionOrder(sessions.filter((session) => !sessionIsArchived(session)));
  let end = ordered.length;
  while (end && isFavorite(ordered[end - 1])) end--;
  return ordered.slice(0, end);
}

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
  previousRecents?: Map<string, SearchAnswer>;
};

const NO_MACHINES: string[] = [];

// Nothing asked yet, so no needle is answered: not even the recents' blank one.
const NO_SEARCH: SearchAnswers = {
  needle: null,
  scopeKey: '',
  asked: NO_MACHINES,
  byMachine: new Map(),
};

export function useSearch(
  { query, isSearchOpen }: Props,
  { scope, connsRef, machinesRef, fleetKey }: ReturnType<typeof useFleet>,
) {
  // Keep raw field input separate from the settled search needle; filtering, ranking
  // and network work update only once typing pauses.
  const [searchNeedle, setSearchNeedle] = useState(() => query.trim());
  const next = query.trim();
  if (!next && searchNeedle) setSearchNeedle('');
  useEffect(() => {
    if (!next || next === searchNeedle) return;
    const timer = window.setTimeout(() => setSearchNeedle(next), SEARCH_DEBOUNCE_MS);
    return () => window.clearTimeout(timer);
  }, [next, searchNeedle]);
  // Every machine's answer to ONE question, filed under the needle it answered — a
  // fleet search is several round trips that land at different times, and the
  // screen has to be able to say which of them are still out. A machine answers
  // with its rows and where they matched in the same read.
  const [searchAnswers, setSearchAnswers] = useState<SearchAnswers>(NO_SEARCH);
  const searchControllerRef = useRef<AbortController | null>(null);
  const searchPagesRef = useRef(new Set<string>());
  // MACHINES THAT WENT SILENT ON A SEARCH. A ref, not state: nothing on screen reads it
  // (the answers already say who could not be reached) and a re-render for it would
  // restart the very effect that writes it.
  const searchSilentRef = useRef(new Set<string>());
  // THE QUESTION ON THE WIRE while the dialog is open: the settled needle, or the
  // RECENTS (`''`) while the field is blank, as the terminal's switcher lists them
  // before a word is typed. Words the pause has not settled yet ask nothing: recents
  // asked then would be a round trip nobody waits for.
  const searchQuestion = !isSearchOpen ? null : searchNeedle || (query.trim() ? null : '');
  const searchFilter = useSessionSearchScope(scope);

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
      // A gateway does not search for a guest.
      connsRef.current.filter((conn) => !clientFor(conn).isMember),
      machinesRef.current,
      searchFilter.machine,
      searchSilentRef.current,
    );
    setSearchAnswers((previous) => ({
      // Keep the last page visible without counting it as a new reply.
      previousRecents: needle === '' && previous.needle === '' && previous.scopeKey === searchFilter.key
        ? previous.byMachine
        : undefined,
      needle,
      scopeKey: searchFilter.key,
      asked: fanout.asked.filter(searchFilter.accepts),
      byMachine: new Map(fanout.dark.filter(searchFilter.accepts).map((key) => [key, UNREACHED])),
    }));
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
  }, [searchQuestion, fleetKey, scope, searchFilter, connsRef, machinesRef]);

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
  return {
    searchNeedle, searchSilentRef, searchFilter, typed, searching, searched, live, searchAsked, searchHasMore,
    searchPaging, searchPageError, searchTotal, loadMoreSearch,
  };
}

function emptySearchMessage(searching: boolean, pending: boolean, asked: number, answered: number, unreached: number) {
  if (pending) {
    if (searching) return 'Searching...';
    return asked > 1 ? `Reading recent sessions: ${answered} of ${asked} machines.` : 'Reading recent sessions...';
  }
  if (!unreached) return searching ? 'No matching sessions' : 'No recent sessions';
  if (unreached === asked) return asked > 1 ? 'No machine answered.' : 'This machine did not answer.';
  if (searching) return 'No matches on the machines that answered.';
  return `No recent sessions on the machines that answered. ${unreached} did not answer.`;
}

export function useSearchStatus(
  { isSearchOpen }: Props,
  { searchNeedle, typed, searching, live, searchAsked }: ReturnType<typeof useSearch>,
) {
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
  const emptySearchStatus = emptySearchMessage(
    searching, searchPending, searchAsked.length, searchAnswered.size, searchUnreached.size,
  );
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
  return {
    searchAnswered, searchPending, searchUnreached, emptySearchStatus, matches, searchRows,
  };
}

function matchesDraft(
  filter: ReturnType<typeof useSessionSearchScope>,
  machine: FleetMachine,
  session: Session,
  draft: Parameters<typeof draftSearchText>[0],
  needle: string,
) {
  return filter.includes(machine.conn, session) && draftSearchText(draft).includes(needle);
}

export function useMatches(
  { isSearchOpen }: Props,
  { searchNeedle, searchFilter, searching, live }: ReturnType<typeof useSearch>,
  { draftMessages }: ReturnType<typeof useFleet>,
  { searchRows }: ReturnType<typeof useSearchStatus>,
  { inScope, openRow, openSid }: ListedSessions,
) {
  // WHAT THE SEARCH FOUND is each machine's own answer: the recents while the field is
  // blank, else the sessions the query matched, both in the gateway's order. Filtering
  // happens INSIDE each machine: two checkouts of the same repo on two machines are two
  // projects, and a folder name never merges them.
  //
  // The recents use the list's own recency: the newest message first. Keep the open row
  // available when it falls outside the gateway's recent window, but do not pin it ahead
  // of newer work.
  const removals = useRemovals();
  const found = useMemo(() => {
    if (!isSearchOpen) return [];
    const needle = searchNeedle.toLowerCase();
    return inScope.filter((machine) => searchFilter.accepts(machineKey(machine.conn))).map((machine) => {
      const api = clientFor(machine.conn);
      // Show the loaded list while recents are in flight. An empty reply still wins.
      const key = machineKey(machine.conn);
      const previous = live?.previousRecents?.get(key);
      const recentPage = searchRows.get(key) ?? (previous?.reached ? previous.rows : undefined);
      const loaded = recentPage ?? (!needle && !searching
        ? loadedRecents(machine.sessions ?? []).filter((session) => searchFilter.includes(machine.conn, session))
        : []);
      const answered = loaded.filter((session) => !api.isSessionDeleted(session.id) && !hidesSession(removals, api.base, session));
      const isOpen = (session: Session) => sessionRowKey(machine.conn, session.id) === openRow;
      // The recents are painted as the gateway answered them: freshest first. Newer work
      // can push the open session out of their window; the row this device holds for it
      // stands in, because the session in use is recent work.
      if (!needle) {
        const open =
          answered.find(isOpen) ??
          (recentPage !== undefined && openSid !== null &&
          sessionRowKey(machine.conn, openSid) === openRow &&
          !api.isSessionDeleted(openSid)
            ? (machine.sessions?.find(isOpen) ?? api.cachedSession(openSid))
            : null);
        const rows = open && !hidesSession(removals, api.base, open) && searchFilter.includes(machine.conn, open)
          ? [open, ...answered.filter((session) => session.id !== open.id)]
          : answered;
        return { machine, sessions: sessionOrder(rows) };
      }
      const draftMatches = (session: Session) => {
        const draft = draftMessages[draftMessageKey(api.base, session.id)];
        return matchesDraft(searchFilter, machine, session, draft, needle);
      };
      // The one thing no gateway can match: the words and file names waiting in THIS
      // device's composer. A loaded row whose unsent draft holds the query joins the
      // answer, in the same recency order.
      const answeredIds = new Set(answered.map((session) => session.id));
      const drafted = (machine.sessions ?? []).filter(
        (session) =>
          !answeredIds.has(session.id) &&
          !api.isSessionDeleted(session.id) &&
          !hidesSession(removals, api.base, session) && draftMatches(session),
      );
      return { machine, sessions: sessionOrder([...answered, ...drafted]) };
    });
  }, [removals, isSearchOpen, inScope, searching, searchNeedle, live, searchRows, draftMessages, openRow, openSid, searchFilter]);

  // A search is a FLEET question: it runs on every machine in scope, so the dialog
  // reports what came back and from how many of them.
  const searchCounts = useMemo(() => searchTally(found), [found]);
  return {
    found, searchCounts,
  };
}

export function useSearchSelection(
  { onOpen, isSearchOpen, openSession = null }: Props,
  { searchNeedle, searching }: ReturnType<typeof useSearch>,
  { matches }: ReturnType<typeof useSearchStatus>,
  { openRow }: ListedSessions,
  { found }: ReturnType<typeof useMatches>,
  { rowCommands }: ReturnType<typeof useSessionCommands>,
) {
  // THE ROW THE ARROWS PICKED: the one last picked while it is still a result, else the
  // session in use when the list holds it, else the first row. Enter opens it.
  const [pick, setPick] = useState<string | null>(null);
  if (!isSearchOpen && pick !== null) setPick(null);
  // The rows in the order the dialog paints them: flat, machine by machine.
  const foundRows = useMemo(
    () =>
      found.flatMap(({ machine, sessions: rows }) =>
        rows.map((session) => ({ session, conn: machine.conn, key: sessionRowKey(machine.conn, session.id) })),
      ),
    [found],
  );
  const current = isSearchOpen ? openSession : null;
  const local = useOpenSessionHits(current ? clientFor(current.conn) : null, current?.sid ?? '', searchNeedle);
  const selection = searchSelection(local.shown, foundRows, openRow, pick);
  const { pickedKey } = selection;
  // A result opens at its first matching message, or as the session when only its title
  // matched or no query was typed.
  const openResult = useCallback(
    (row: { conn: GatewayConn; session: Session }, hit: SessionMatchHit | null) => {
      rowCommands.read?.(row.conn, row.session);
      if (!hit?.turnId) {
        void rowCommands.open(row.conn, row.session.id);
        return;
      }
      void onOpen(row.conn, row.session.id, false, {
        turnId: hit.turnId,
        turnPosition: hit.turnPosition,
        side: hit.side,
        part: hit.part,
        terms: hit.turnPosition === undefined ? [] : searchTerms(searchNeedle),
      });
    },
    [onOpen, rowCommands, searchNeedle],
  );
  const searchMatch = useCallback(
    (session: Session) => (searching ? (matches?.get(session.id) ?? null) : null),
    [searching, matches],
  );
  const openPicked = () => {
    const result = selection.picked;
    if (!result) return;
    if ('hit' in result) {
      if (current) void onOpen(current.conn, current.sid, false, local.targetAt(result.hit));
    } else {
      openResult(result, searchMatch(result.session)?.hits.find(hit => hit.turnId) ?? null);
    }
  };
  return {
    setPick, foundRows, local, selection, pickedKey, openResult, searchMatch, openPicked,
  };
}
