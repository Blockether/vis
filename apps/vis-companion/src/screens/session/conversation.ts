import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { useSessionExport } from '../../components/use-session-export';
import { draftMessageKey, sessionTitle } from '../../lib/draft-messages';
import { sessionIsArchived } from '../../lib/fleet';
import type { GatewayClient } from '../../lib/gateway';
import { noticeOf } from '../../lib/notification';
import type { RunningTurn } from '../../lib/running-turn';
import { useSessionActive } from '../../lib/session-active';
import type { SessionSubscriptionHub } from '../../lib/subscriptions';
import type { Session, TranscriptAttachment, TranscriptTurn } from '../../lib/types';
import { visibleAnsweredTurnCount } from '../../lib/unread';
import { useNotices } from '../../lib/use-notices';
import { onWake } from '../../lib/wake';
import { applyFiledViews, type FiledView } from './filed-views';
import type { SessionParts } from './model';
import { rememberRows, trimRecordingMetadata, type AttachmentRowCache } from './recording-data';
import { cancelledTurnSeed, seedRunningTurn, type ScreenRunningTurn } from './turn-data';

/** The hub's state now: `subscribeConnection` reports it before it returns. */
export function currentConnection(subscriptions: SessionSubscriptionHub, sid: string): boolean {
  let connected = false;
  subscriptions.subscribeConnection((live) => {
    connected = live;
  }, sid)();
  return connected;
}

export function useConversation({
  route: { client, sid },
}: Pick<SessionParts, 'route'>) {
  // The device rotates freely here. A flip is survived rather than forbidden:
  // `lib/viewport.ts` holds a rotation window open for the whole animation, and
  // every measurement in this screen (the `ResizeObserver` below, the thinking
  // bands in `ChatContent`) simply stops running inside it — the intermediate
  // widths are transitional and every answer taken from them is thrown away.
  // Every screen-level snapshot is seeded from the client's cache: reopening a
  // session paints its last known transcript on the FIRST frame and revalidates
  // underneath, instead of holding the loading sheet over ready-to-paint rows.
  const activityHistorySource = useMemo(
    () => ({
      load: (id: string, after: number, query: string, signal: AbortSignal) =>
        client.activityPage(sid, id, after, query, signal),
      exportText: async (id: string, revision: number, signal: AbortSignal) =>
        (await client.activityExport(sid, id, signal, revision)).text(),
    }),
    [client, sid],
  );
  const openingTranscript = useMemo(() => client.cachedTranscript(sid), [client, sid]);
  const [session, setSession] = useState<Session | null>(() => client.cachedSession(sid));
  const [transcriptRows, setTurns] = useState<TranscriptTurn[]>(() => openingTranscript ?? []);
  const [filedViews, setFiledViews] = useState<{
    client: GatewayClient; sid: string; records: ReadonlyMap<string, FiledView>;
  }>();
  // Transcript requests can finish out of order. An absent record in their rows
  // never overrides a view close that the gateway has already filed.
  const turns = useMemo(() => filedViews?.client === client && filedViews.sid === sid
    ? applyFiledViews(transcriptRows, filedViews.records) : transcriptRows, [client, sid, filedViews, transcriptRows]);
  // Whether the turns on screen were confirmed against the gateway during THIS
  // visit. Cached rows paint the first frame, but a cached 'running' row is a
  // placeholder with no outcome: rendered before confirmation it spins and
  // counts elapsed time for a turn that may already be cancelled or done.
  const [turnsFresh, setTurnsFresh] = useState(false);
  // The composer holds a DRAFT MESSAGE, not a keystroke buffer: unsent text
  // survives leaving for the session list, backgrounding, and killing the app.
  // The seed is synchronous off the in-memory mirror so a revisit paints what you
  // typed on the FIRST frame; the effect below covers the cold start, where
  // storage still has to be read.
  const draftMessageId = draftMessageKey(client.base, sid);
  const previewSession = useMemo(() => ({ key: draftMessageId, sid, client }), [draftMessageId, sid, client]);
  // An archived session is read-only: the gateway takes no new turn in it.
  const [refusedDraft, setRefusedDraft] = useState<string | null>(null);
  const isArchived = refusedDraft === draftMessageId || (session !== null && sessionIsArchived(session));
  const [isUnarchiving, setUnarchiving] = useState(false);
  const [unarchiveError, setUnarchiveError] = useState<{ key: string; message: string } | null>(null);
  const archiveRevisionRef = useRef(0);

  return {
    activityHistorySource, openingTranscript, session, setSession, setTurns, setFiledViews, turns,
    turnsFresh, setTurnsFresh, draftMessageId, previewSession, setRefusedDraft, isArchived, isUnarchiving,
    setUnarchiving, unarchiveError, setUnarchiveError, archiveRevisionRef,
  };
}

export function useSessionNotices({
  route: { subscriptions, sid },
}: Pick<SessionParts, 'route'>) {
  const [error, setError] = useState<string | null>(null);
  // The toasts of this session: the `vis.notice` notices and the result of an export.
  const notices = useNotices();
  const { push: pushNotice, clear: clearNotices } = notices;
  useEffect(() => {
    const stop = subscriptions.subscribeSession(sid, (event) => {
      const next = noticeOf(event);
      if (next) pushNotice(next);
    });
    return () => {
      stop();
      clearNotices();
    };
  }, [subscriptions, sid, pushNotice, clearNotices]);
  const sessionExport = useSessionExport(notices);
  const surfaceRef = useRef<HTMLElement>(null);

  return { error, setError, notices, sessionExport, surfaceRef };
}

export function useTurnState({
  route: { client, subscriptions, sid, fresh },
  conversation: { openingTranscript, session, turns },
}: Pick<SessionParts, 'route' | 'conversation'>) {
  // A cached transcript is already the honest first frame. Reserve the veil for
  // a genuinely cold open while its first transcript page crosses the network.
  const [loading, setLoading] = useState(() => !fresh && openingTranscript === null);
  // Open on the hub's real state: a first frame that says "Reconnecting" over a live
  // socket flashes in the header on every switch.
  const [detailLabels, setDetailLabels] = useState<{ sid: string; agentName?: string; goal?: Session['goal'] } | null>(null);
  const sessionAgentName = (detailLabels?.sid === sid ? detailLabels.agentName : undefined) ?? session?.agent_name;
  const sessionGoal = detailLabels?.sid === sid && detailLabels.goal !== undefined ? detailLabels.goal : session?.goal;
  const [connected, setConnected] = useState(() => currentConnection(subscriptions, sid));
  // A turn that was already running when the screen opened is restored, not new.
  const [openedAt] = useState(() => Date.now());
  // The bubble this screen re-enters with, resolved ONCE at mount.
  const [runningTurnSeed] = useState(() => seedRunningTurn(client, sid));
  const [running, setRunning] = useState(runningTurnSeed?.status === 'running');
  const [runningTurn, setRunningTurn] = useState<RunningTurn | null>(runningTurnSeed ?? null);
  const [cancelledTurnSnapshots, setCancelledTurnSnapshots] = useState<
    ReadonlyMap<string, RunningTurn>
  >(() => cancelledTurnSeed(client, sid));
  // A finished turn painted from its bubble until its durable row lands. See
  // `retiredTurnAwaitingRow`. The ref lets `settle` hand it over without a stale read.
  const [settlingTurn, setSettlingTurn] = useState<RunningTurn | null>(null);
  const settlingTurnRef = useRef<RunningTurn | null>(null);
  const attachmentScope = useMemo(() => new Set([...turns.map((turn) => turn.turn_id), runningTurn?.id, settlingTurn?.id]),
    [turns, runningTurn?.id, settlingTurn?.id]);
  const [attachmentCache, setAttachmentCache] = useState<AttachmentRowCache>(() => ({
    scope: attachmentScope, recent: new Map(), metadata: new Map(),
  }));
  if (attachmentCache.scope !== attachmentScope) {
    setAttachmentCache({ ...attachmentCache, scope: attachmentScope,
      metadata: trimRecordingMetadata(attachmentCache.metadata, attachmentScope),
    });
  }
  const { recent: attachmentRows, metadata: recordingMetadata } = attachmentCache;
  const rememberAttachmentRows = useCallback((tid: string, rows: TranscriptAttachment[]) => {
    if (rows.length) setAttachmentCache((held) => rememberRows(held, tid, rows));
  }, []);
  const turnsRef = useRef<TranscriptTurn[]>([]);

  return {
    loading, setLoading, setDetailLabels, sessionAgentName, sessionGoal, connected, setConnected, openedAt,
    runningTurnSeed, running, setRunning, runningTurn, setRunningTurn, cancelledTurnSnapshots,
    setCancelledTurnSnapshots, settlingTurn, setSettlingTurn, settlingTurnRef, setAttachmentCache,
    attachmentRows, recordingMetadata, rememberAttachmentRows, turnsRef,
  };
}

export function useReadStatus({
  route: { client, sid },
  conversation: { session, turns },
  turnState: { runningTurn },
}: Pick<SessionParts, 'route' | 'conversation' | 'turnState'>) {
  // Opening a conversation reads every answer the gateway has already settled, even
  // when this device has not fetched the session detail or transcript yet. Later marks
  // name only answers actually visible here, including a terminal bubble awaiting its row.
  const markedOpenRef = useRef(false);
  const readTurns = useMemo(
    () => visibleAnsweredTurnCount(session, turns, runningTurn?.status, runningTurn?.requestKind),
    [session, turns, runningTurn],
  );
  // A screen in the background is not read: it is marked when it comes to the front.
  const isActive = useSessionActive();
  useEffect(() => {
    if (!isActive) return;
    if (!markedOpenRef.current) {
      markedOpenRef.current = true;
      void client.markSessionRead(sid);
    } else if (document.visibilityState !== 'hidden') {
      void client.markSessionRead(sid, readTurns);
    }
    // A mounted session may stay in the background through a suspend. Waking is a read.
    return onWake(() => void client.markSessionRead(sid, readTurns));
  }, [client, sid, readTurns, isActive]);

  return { isActive };
}

export function useRunningTurnState({
  route: { sid },
  turnState: { runningTurnSeed, setRunningTurn },
}: Pick<SessionParts, 'route' | 'turnState'>) {
  const runningTurnRef = useRef<ScreenRunningTurn | null>(runningTurnSeed ?? null);
  const updateRunningTurn = useCallback((update: (turn: ScreenRunningTurn | null) => ScreenRunningTurn | null) => {
    const next = update(runningTurnRef.current);
    runningTurnRef.current = next;
    setRunningTurn(next);
  }, [setRunningTurn]);
  // The sid whose bubble the cache effect last wrote, so a session switch never
  // stores the outgoing bubble under the incoming id.
  const runningTurnSidRef = useRef(sid);
  // Turns that this screen settled from a terminal frame or a registry verdict. They
  // really ended, so a stale `live` session row must never reopen their bubbles.
  const endedTurnIdsRef = useRef(new Set<string>());

  return { runningTurnRef, updateRunningTurn, runningTurnSidRef, endedTurnIdsRef };
}

export function buildSessionTitle({
  conversation: { session, turns },
  draft: { prompt },
  turnState: { runningTurn },
}: Pick<SessionParts, 'conversation' | 'draft' | 'turnState'>) {
  // The draft names only a session that has sent nothing. After that, typing the next
  // message must not rename the header.
  const unsent = session && !session.turn_count && turns.length === 0 && !runningTurn;
  const title = sessionTitle(session?.title, turns[0]?.request, runningTurn?.request, unsent ? prompt : undefined);

  return { title };
}
