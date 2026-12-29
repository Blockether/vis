import { useCallback, useEffect, useLayoutEffect, useRef, useState } from 'react';
import type { QueueEdit } from '../../components/QueueEditDialog';
import { hasAttachmentBytes, pendingFromGateway, type PendingAttachment } from '../../lib/attachments';
import { withAttachmentReference } from '../../lib/attachment-identity';
import { restoreImageReferences, withoutReferences } from '../../lib/composer-images';
import { draftHoldsSend } from '../../lib/draft-messages';
import {
  isCommandRequest, mergeQueueBacklog, reorderQueuedTurns, type QueueDelta, type QueueOrderDelta,
} from '../../lib/gateway';
import type { ComposerPaste } from '../../lib/paste';
import type { PromptRecall } from '../../lib/prompt-history';
import type { AttachmentPreview, QueuePausedMarker, Turn } from '../../lib/wire.generated';
import type { GatewayAttachment, QueuedTurn, HeldAttachment } from '../../lib/types';
import { randomUuid } from '../../lib/uuid';
import type { SessionParts } from './model';
import { turnHasStarted } from './turn-data';

type Delivery = NonNullable<QueuedTurn['deliver']>;

/** A change of the queue that the gateway did not confirm yet: the order, and the new delivery of some rows. */
type QueueMove = { order: string[]; preview: boolean; deliver?: Readonly<Record<string, Delivery>> };

function deliverQueued(rows: QueuedTurn[], deliver: QueueMove['deliver']): QueuedTurn[] {
  return deliver ? rows.map((row) => (deliver[row.turnId] ? { ...row, deliver: deliver[row.turnId] } : row)) : rows;
}

/** Decide queue ownership from the returned turn status, never lagging local state. */
/** The stand-ins that no row of the queue answers yet; the same array when none ended. */
function endedStandIns(queued: QueuedTurn[], standIns: QueuedTurn[]): QueuedTurn[] {
  const ids = new Set(queued.map((row) => row.turnId));
  const texts = queued.map((row) => row.request);
  const left = standIns.filter((row) => {
    if (row.boundId) return !ids.has(row.boundId);
    const at = texts.indexOf(row.request);
    if (at < 0) return true;
    texts.splice(at, 1);
    return false;
  });
  return left.length === standIns.length ? standIns : left;
}

export function useTurnQueue({
  route: { client, sid },
  conversation: { turns },
  turnState: { runningTurn },
}: Pick<SessionParts, 'route' | 'conversation' | 'turnState'>) {
  const [queued, setQueued] = useState<QueuedTurn[]>(() => client.cachedQueuedTurns(sid) ?? []);
  // Queue reads can race newer live removals. Accept a row only when its last live
  // delta predates the read that returned it. Count changes, not milliseconds.
  const queueRevisionRef = useRef(0);
  const queueDeltasRef = useRef(new Map<string, QueueDelta>());
  const queueOrderRef = useRef<QueueOrderDelta | null>(null);
  // Preview a move without changing the order used to recover from a refusal.
  const [queueMove, setQueueMove] = useState<QueueMove | null>(null);
  // A queued send clears the composer at once, but the gateway names the row later. Its
  // stand-in keeps the tray in place meanwhile, so the transcript does not slide down and back.
  const [sendingQueued, setSendingQueued] = useState<QueuedTurn[]>([]);
  const sendingQueuedCountRef = useRef(0);
  const orderedQueue = deliverQueued(queueMove?.preview ? reorderQueuedTurns(queued, queueMove.order) : queued, queueMove?.deliver);
  const visibleQueue = sendingQueued.length ? [...orderedQueue, ...sendingQueued] : orderedQueue;
  // A row the gateway shows, by a frame or a read, ends its stand-in for good: by id once
  // the reply named it, else the first unnamed stand-in with the same text.
  if (sendingQueued.length) {
    const left = endedStandIns(queued, sendingQueued);
    if (left !== sendingQueued) setSendingQueued(left);
  }
  const noteQueueDelta = useCallback(
    (tid: string, row: QueuedTurn | null) => {
      if (!tid) return;
      queueDeltasRef.current.set(tid, { at: ++queueRevisionRef.current, row });
      // The gateway's word on a turn replaces its stand-in: by id once the reply named it,
      // else the first unnamed one with the same text.
      setSendingQueued((current) => {
        if (!current.length) return current;
        const at = current.findIndex((item) => item.boundId === tid);
        const match = at >= 0 ? at : row ? current.findIndex((item) => !item.boundId && item.request === row.request) : -1;
        return match < 0 ? current : current.filter((_, index) => index !== match);
      });
      if (!row) client.forgetQueuedTurn(sid, tid);
    },
    [client, sid],
  );
  const noteQueueOrder = useCallback(
    (order: readonly string[]) => {
      queueOrderRef.current = { at: ++queueRevisionRef.current, order };
      client.noteQueuedTurnOrder(sid, order);
      setQueued((current) => reorderQueuedTurns(current, order));
    },
    [client, sid],
  );
  const acceptQueueBacklog = useCallback(
    (rows: QueuedTurn[], readStartedAt: number) => {
      const move = queueOrderRef.current;
      const merged = mergeQueueBacklog(rows, queueDeltasRef.current, readStartedAt, move);
      // The read has just rewritten the snapshot with the stale rows in it.
      for (const tid of merged.forget) client.forgetQueuedTurn(sid, tid);
      if (move && move.at >= readStartedAt) client.noteQueuedTurnOrder(sid, move.order);
      setQueued(merged.rows);
      return merged.rows;
    },
    [client, sid],
  );
  // A turn that the transcript or the bubble shows has left the queue. The frame that
  // says so, `turn.queued.drained`, is live-only, and the queue read after a wake can
  // fail or wait. The durable row is the proof that a wake and a cold start always hold.
  const [drained, setDrained] = useState<{ sid: string; ids: Set<string> }>();
  if (queued.length) {
    const ids = new Set(queued.filter((row) => turnHasStarted(row.turnId, turns, runningTurn?.id))
      .map((row) => row.turnId));
    if (ids.size) {
      setQueued(queued.filter((row) => !ids.has(row.turnId)));
      setDrained({ sid, ids });
    }
  }
  useLayoutEffect(() => {
    if (drained?.sid !== sid) return;
    for (const id of drained.ids) {
      queueDeltasRef.current.set(id, { at: ++queueRevisionRef.current, row: null });
      client.forgetQueuedTurn(sid, id);
    }
  }, [client, drained, sid]);
  const [queuePaused, setQueuePaused] = useState<QueuePausedMarker | null>(null);
  // In-flight snapshots must not undo a newer live pause or resume.
  const queuePausedRevisionRef = useRef(0);

  return {
    queued, setQueued, queueRevisionRef, queueDeltasRef, queueOrderRef, queueMove, setQueueMove,
    setSendingQueued, sendingQueuedCountRef, visibleQueue, noteQueueDelta, noteQueueOrder,
    acceptQueueBacklog, setDrained, queuePaused, setQueuePaused, queuePausedRevisionRef,
  };
}

export function useQueuedDrafts({
  route: { client, sid },
  conversation: { draftMessageId },
  draft: { composerRef, attachmentsRef, imageCounterRef, setPrompt },
  sessionNotices: { setError },
  turnState: { turnsRef },
  turnQueue: { queued, setQueued, queueOrderRef, queueMove, setQueueMove, noteQueueOrder },
  completionState: { recallHistory, promptRecallRef, recallDraftRef },
  draftAttachments: { intakeGenerationRef, setAttachments, setPastes },
}: Pick<SessionParts,
  'route' | 'conversation' | 'draft' | 'sessionNotices' | 'turnState' | 'turnQueue' | 'completionState' |
  'draftAttachments'
>) {
  // turn id -> what THIS device authored for a message it queued behind the running
  // turn. A user cancel drops the whole pre-cancel backlog server-side
  // (`drop-cancelled-backlog!`), so without a local copy the text, its pastes and its
  // images would simply be gone. Keyed by turn id, so rows queued from the TUI or
  // another device are absent here and stay THEIR editor's business.
  const authoredQueueRef = useRef<
    Map<
      string,
      {
        request: string;
        attachments: PendingAttachment[];
        pastes: Map<number, ComposerPaste>;
      }
    >
  >(new Map());
  const rememberQueued = (
    turnId: string | undefined,
    authored: {
      request: string;
      attachments: PendingAttachment[];
      pastes: Map<number, ComposerPaste>;
    },
  ) => {
    if (!turnId) return;
    const map = authoredQueueRef.current;
    map.set(turnId, authored);
    // Bounded like `sentAttachmentsRef`: a backlog this long is not coming back.
    while (map.size > 16) {
      const oldest = map.keys().next();
      if (oldest.done) break;
      map.delete(oldest.value);
    }
  };
  // Turn ids whose text has already been pulled back into the composer by a cancel.
  // A user cancel drops the pre-cancel backlog server-side and broadcasts one
  // `turn.queued.deleted` (reason `cancelled`) per row, while `cancel()` on THIS
  // device also restores its own tray straight away — this set is what stops the
  // same words landing in the box twice.
  const restoredQueueRef = useRef<Set<string>>(new Set());
  // Stop means stop, but the words the user already wrote are theirs. Every row a
  // cancel dropped comes back into the composer draft — whoever queued it, and
  // whichever channel pressed stop — appended after whatever is already typed and
  // never auto-sent. The draft is persisted per session, so leaving the screen (or
  // the app) does not lose it. Same contract the TUI honours in `:sync-queued-turn`
  // / `:restore-pending-to-input`.
  const restoreComposerImages = useCallback(
    (text: string, incoming: PendingAttachment[], prepend = false) => {
      const current = composerRef.current?.value ?? '';
      const restored = restoreImageReferences(
        current,
        attachmentsRef.current,
        text,
        incoming,
        imageCounterRef.current,
      );
      imageCounterRef.current = restored.counter;
      const joined = prepend
        ? [restored.text, current].filter(Boolean).join('\n\n')
        : [current.trimEnd(), restored.text].filter(Boolean).join('\n\n');
      setPrompt(joined);
      setAttachments(restored.attachments);
      return joined;
    },
    [setPrompt, setAttachments, composerRef, attachmentsRef, imageCounterRef],
  );

  // The turns that the gateway named with the key of a send. The answer to a send can get
  // lost, but its turn still comes with an event or with the next attach.
  const landedRef = useRef(new Map<string, Pick<Turn, 'turn_id' | 'status'>>());
  const noteLanded = useCallback((key: string, turn: Pick<Turn, 'turn_id' | 'status'>) => {
    const landed = landedRef.current;
    landed.delete(key);
    landed.set(key, turn);
    while (landed.size > 32) landed.delete(landed.keys().next().value!);
    if (!draftHoldsSend(draftMessageId, key)) return;
    // The message came back to the composer, but the gateway has it.
    setAttachments([]);
    setPrompt('');
    setPastes(new Map());
    setError(null);
  }, [draftMessageId, setAttachments, setPrompt, setPastes, setError]);

  // A recalled prompt comes back with the images it was sent with; leaving the
  // recall gives the draft its own attachments back.
  const recallAttachments = (recall: PromptRecall | null, text: string) => {
    const draft = recallDraftRef.current;
    if (!recall) {
      recallDraftRef.current = null;
      setAttachments(draft?.attachments ?? []);
      imageCounterRef.current = draft?.counter ?? 0;
      return;
    }
    const aside = draft?.attachments ?? [];
    const apply = (rows: HeldAttachment[]) => {
      const incoming = rows.filter(hasAttachmentBytes).map(pendingFromGateway);
      const restored = restoreImageReferences('', [], text, incoming, 0);
      imageCounterRef.current = restored.counter;
      setAttachments(restored.attachments, aside);
    };
    const turnId = recallHistory[recall.index]?.turnId;
    const cached = turnId ? client.cachedSentAttachments(sid, turnId) : undefined;
    const rows = cached?.length
      ? cached
      : (turnsRef.current.find((turn) => turn.turn_id === turnId)?.attachments ?? []);
    apply(rows);
    if (!turnId || !rows.length || rows.every(hasAttachmentBytes)) return;
    // The transcript holds descriptors only; the bytes come from the gateway.
    void client
      .fetchTurnAttachments(sid, turnId)
      .then((read) => {
        const still = promptRecallRef.current;
        if (still?.index !== recall.index || composerRef.current?.value !== text) return;
        apply(read);
      })
      .catch(() => undefined);
  };

  // The words come back at once, without a marker that has no picture. The files follow
  // when the read that `cancel` began, or a new one, still gets them from the gateway.
  const restoreWithoutFiles = useCallback((
    turnId: string,
    text: string,
    references: readonly string[],
    held: PendingAttachment[],
  ) => {
    const visit = intakeGenerationRef.current;
    const before = composerRef.current?.value ?? '';
    const words = withoutReferences(text, references).trim();
    const shown = words ? restoreComposerImages(words, []) : before;
    const give = (rows: HeldAttachment[]) => {
      if (visit !== intakeGenerationRef.current) return;
      const read = rows.filter(hasAttachmentBytes).map(pendingFromGateway);
      const found = read.length ? read : held;
      if (!found.length) return;
      if (composerRef.current?.value === shown) {
        setPrompt(before);
        restoreComposerImages(text, found);
      } else {
        setAttachments((current) => [...current, ...found.map((file) => withAttachmentReference(file))]);
      }
    };
    void client.fetchTurnAttachments(sid, turnId).then(give, () => give([]));
  }, [client, sid, composerRef, intakeGenerationRef, restoreComposerImages, setAttachments, setPrompt]);

  const restoreCancelledQueued = useCallback((
    turnId: string | undefined,
    request: string,
    files: readonly AttachmentPreview[] = [],
  ) => {
    if (!turnId) return;
    const done = restoredQueueRef.current;
    if (done.has(turnId)) return;
    done.add(turnId);
    while (done.size > 64) {
      const oldest = done.values().next();
      if (oldest.done) break;
      done.delete(oldest.value);
    }
    // What THIS device authored wins over the wire text: only the local copy still
    // has the pastes and the image bytes that never travel on the queue mirror.
    const authored = authoredQueueRef.current.get(turnId);
    authoredQueueRef.current.delete(turnId);
    const text = (authored?.request || request || '').trim();
    // Without the authored copy (the screen was opened again, or the stop came from
    // another channel) the client still holds the bytes it sent.
    const attachments =
      authored?.attachments ??
      (client.cachedSentAttachments(sid, turnId) ?? []).filter(hasAttachmentBytes).map(pendingFromGateway);
    // A file with a path is on the gateway, and the message only names it.
    const sent = authored ? [] : files.filter((file) => !file.path);
    if (sent.length > attachments.length) {
      restoreWithoutFiles(turnId, text, sent.flatMap((file) => file.reference ?? []), attachments);
    } else if (text || attachments.length) {
      restoreComposerImages(text, attachments);
    }
    if (authored?.pastes.size) {
      setPastes((current) => {
        const next = new Map(current);
        for (const [id, paste] of authored.pastes) if (!next.has(id)) next.set(id, paste);
        return next;
      });
    }
  }, [client, sid, restoreComposerImages, restoreWithoutFiles, setPastes]);

  const [queueEdit, setQueueEdit] = useState<QueueEdit | null>(null);
  const editing = useRef(false);
  if (queueEdit && queueEdit.sid !== sid) setQueueEdit(null);
  useEffect(() => {
    editing.current = false;
  }, [sid]);
  const editQueued = async (item: QueuedTurn) => {
    if (editing.current || queueEdit) return;
    editing.current = true;
    const visit = intakeGenerationRef.current;
    const token = randomUuid();
    const tid = item.turnId;
    await client.editQueuedTurn(sid, tid, token, 'hold').then(async (held) => {
      if (visit !== intakeGenerationRef.current) {
        await client.editQueuedTurn(sid, tid, token, 'cancel');
        return;
      }
      setQueueEdit({ sid, item: held, token });
    }).finally(() => {
      if (visit === intakeGenerationRef.current) editing.current = false;
    });
  };
  // Show the new order and delivery at once. A refusal takes them back.
  const arrangeQueued = (order: string[], deliver: QueueMove['deliver'], send: () => Promise<unknown>) => {
    if (queueMove) return;
    const visit = intakeGenerationRef.current;
    const previous = queueOrderRef.current;
    setQueueMove({ order, preview: true, deliver });
    void send()
      .then(() => {
        if (visit !== intakeGenerationRef.current) return;
        if (queueOrderRef.current === previous) noteQueueOrder(order);
        setQueued((rows) => deliverQueued(rows, deliver));
      })
      .catch((cause: unknown) => {
        if (visit === intakeGenerationRef.current) setError((cause as Error).message);
      })
      .finally(() => {
        if (visit === intakeGenerationRef.current) setQueueMove(null);
      });
  };
  const moveQueued = (item: QueuedTurn, position: number, deliver?: Delivery) => {
    const order = queued.filter((row) => row.turnId !== item.turnId).map((row) => row.turnId);
    order.splice(position - 1, 0, item.turnId);
    arrangeQueued(order, deliver && { [item.turnId]: deliver },
      () => client.moveQueuedTurn(sid, item.turnId, position, deliver));
  };
  const plainQueued = () => queued.filter((row) => !isCommandRequest(row.request));
  /** Give these messages a new delivery, in one preview. */
  const markQueued = (next: (row: QueuedTurn) => Delivery, sendAll?: () => Promise<unknown>) => {
    const deliver: Record<string, Delivery> = {};
    for (const row of plainQueued()) {
      const mode = next(row);
      if (mode !== (row.deliver ?? 'turn_end')) deliver[row.turnId] = mode;
    }
    const changes = Object.entries(deliver);
    if (!changes.length) return;
    arrangeQueued(queued.map((row) => row.turnId), deliver,
      sendAll ?? (() => Promise.all(changes.map(([id, mode]) => client.markQueuedTurn(sid, id, mode)))));
  };
  /** Send exactly these messages into the running turn at its next step. */
  const steerQueued = (ids: readonly string[]) => {
    // The gateway marks the whole queue in one step, so no message can miss the others.
    const isAll = plainQueued().every((row) => ids.includes(row.turnId));
    markQueued((row) => ids.includes(row.turnId) ? 'next_iteration' : row.deliver === 'next_turn' ? 'next_turn' : 'turn_end',
      isAll ? () => client.sendQueueNow(sid) : undefined);
  };
  /** Send exactly these messages together in the next turn. The others wait for their own turns. */
  const gatherQueued = (ids: readonly string[]) => markQueued((row) => !ids.includes(row.turnId) ? 'turn_end'
    : row.deliver === 'next_iteration' ? 'next_iteration' : 'next_turn');
  // The bytes are kept on the CLIENT, not in this screen: leaving the session
  // unmounts `SessionScreen`, and a running turn whose images lived only in screen
  // state came back text-only until the persisted row landed on top.
  const rememberSent = (turnId: string | undefined, sent: GatewayAttachment[]) => {
    client.rememberSentAttachments(sid, turnId, sent);
  };

  return {
    authoredQueueRef, rememberQueued, restoreComposerImages, recallAttachments, restoreCancelledQueued,
    landedRef, noteLanded, queueEdit, setQueueEdit, editQueued, moveQueued, steerQueued, gatherQueued, rememberSent,
  };
}
