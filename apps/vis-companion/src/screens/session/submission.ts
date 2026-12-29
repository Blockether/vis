import { useEffect, useRef, useState } from 'react';
import { isVideoMediaType, memberAttachmentRefusal } from '../../lib/attachments';
import { referencedAttachments } from '../../lib/composer-images';
import { draftContent, peekDraftMessage, returnToDraft } from '../../lib/draft-messages';
import { isLayerUp } from '../../lib/edge-back';
import { projectPath } from '../../lib/fleet';
import { GatewayError, cachedTerminalTurn, isCommandRequest, isSettledTurnStatus } from '../../lib/gateway';
import { collapsePastePlaceholders, expandPastePlaceholders } from '../../lib/paste';
import { isAtBottom } from '../../lib/reading-position';
import type { Turn } from '../../lib/wire.generated';
import type { GatewayAttachment, QueuedTurn } from '../../lib/types';
import { randomUuid } from '../../lib/uuid';
import type { SessionParts } from './model';
import { settledTurnRow } from './turn-data';
import type { RunningTurn } from './live-turn';

function isQueuedSubmission(turn: Pick<Turn, 'status'>): boolean {
  return turn.status === 'queued';
}

/** Whether the gateway refused a turn because the session, or its group, is archived. */
function isArchivedRefusal(cause: unknown): boolean {
  return (
    cause instanceof GatewayError &&
    cause.status === 409 &&
    (cause.body as { error?: { type?: string } } | null)?.error?.type === 'session-archived'
  );
}

export function useSubmissionState() {
  // Do not retire an optimistic bubble while its submit request is still in flight;
  // an overlapping registry read describes the state before that submission.
  const submitsInFlightRef = useRef(0);
  // The turns that ended while a submit waited for its reply. The reply can name one of them.
  const endedInFlightRef = useRef(new Set<string>());
  const [hidePendingPrompt, setHidePendingPrompt] = useState(false);
  const cancelRef = useRef<() => void>(() => undefined);

  return { submitsInFlightRef, endedInFlightRef, hidePendingPrompt, setHidePendingPrompt, cancelRef };
}

export function useSessionSubmission({
  route: { client, subscriptions, sid, onBack, onOpenSession },
  conversation: {
    session, setSession, draftMessageId, setRefusedDraft, isArchived, setUnarchiving, setUnarchiveError,
    archiveRevisionRef,
  },
  draft: { composerRef, attachmentsRef, imageCounterRef, prompt, setPrompt },
  sessionNotices: { setError },
  turnState: { running, setRunning, runningTurn, setRunningTurn, turnsRef },
  turnQueue: { queued, setQueued, queueDeltasRef, setSendingQueued, sendingQueuedCountRef, noteQueueDelta },
  completionState: { setSlashDismissed },
  draftAttachments: { intakeGenerationRef, setAttachments, pastes, setPastes, setComposerNotice },
  voiceState: { voicePhase },
  followState: { scrollRef, setSubmitScrollRequest },
  runningTurnState: { runningTurnRef, updateRunningTurn },
  queuedDrafts: {
    authoredQueueRef, rememberQueued, restoreCancelledQueued, rememberSent, landedRef,
  },
  submissionState: { submitsInFlightRef, endedInFlightRef, setHidePendingPrompt, cancelRef },
  transcriptFollow: { pinToEnd },
  sessionSurfaces: { hideComments, pendingComments },
  speechTranscription: { inVoice },
  draftStorage: { recordComposerDraft },
  recorderOptions: { nativeBusy, currentRecorder },
}: Pick<SessionParts,
  'route' | 'conversation' | 'draft' | 'sessionNotices' | 'turnState' | 'turnQueue' |
  'completionState' | 'draftAttachments' | 'voiceState' | 'followState' | 'runningTurnState' |
  'queuedDrafts' | 'submissionState' | 'transcriptFollow' | 'sessionSurfaces' | 'speechTranscription'
  | 'draftStorage' | 'recorderOptions'
>) {
  // Reuse the keys and session when the same `/new-session` fails.
  // This prevents a second session or a duplicate message.
  const newSessionAttemptRef = useRef<{
    request: string;
    createKey: string;
    turnKey: string;
    sid?: string;
  } | null>(null);

  function showSendRefusal(cause: unknown) {
    if (!isArchivedRefusal(cause)) {
      setError((cause as Error).message);
      return;
    }
    // A refusal gives no timestamp. Keep the draft hidden while we read the row.
    setRefusedDraft(draftMessageId);
    setUnarchiveError(null);
    const visit = intakeGenerationRef.current;
    const revision = ++archiveRevisionRef.current;
    void client.session(sid).then((row) => {
      if (visit !== intakeGenerationRef.current || revision !== archiveRevisionRef.current) return;
      setSession(row);
      setRefusedDraft(null);
    }, () => {
      // The footer still offers Unarchive offline.
    });
  }

  // Unarchive is the way back to work: the gateway answers the row it stamped.
  async function unarchive() {
    const visit = intakeGenerationRef.current;
    setUnarchiving(true);
    setUnarchiveError(null);
    await client.setSessionArchived(sid, false).then((row) => {
      if (visit !== intakeGenerationRef.current) return;
      archiveRevisionRef.current += 1;
      setSession(row);
      setRefusedDraft(null);
    }).catch((cause: unknown) => {
      if (visit === intakeGenerationRef.current) setUnarchiveError({ key: draftMessageId, message: (cause as Error).message });
    }).finally(() => {
      setUnarchiving(false);
    });
  }

  /** `isNow` puts the message into the running turn at its next step instead of the queue. */
  async function send({ isNow = false }: { isNow?: boolean } = {}) {
    // iOS may commit an autocorrection into the native textarea before React has
    // delivered the matching change event. Read the control at the press boundary
    // so the turn carries the text the operator can actually see.
    const authoredRequest = (composerRef.current?.value ?? prompt).trim();
    const ownedAttachments = referencedAttachments(
      composerRef.current?.value ?? prompt,
      attachmentsRef.current,
    );
    const request =
      expandPastePlaceholders(authoredRequest, pastes) ||
      (ownedAttachments.length ? 'Please inspect the attached file(s).' : '');
    // The fallback exists only to give the model a non-blank turn. The transcript
    // shows what the human actually authored: for attachment-only turns, the media.
    const displayRequest = collapsePastePlaceholders(authoredRequest, pastes);
    // Saved app comments go with the message, and may be all that it holds.
    const comments = pendingComments;
    const sentComments = comments.map(({ view_id, node_id, thread_id, reference }) => ({
      view_id,
      node_id,
      thread_id,
      ...(authoredRequest.includes(reference) ? { reference } : {}),
    }));
    if (inVoice || (!request && !comments.length) || voicePhase !== 'idle' || nativeBusy || isArchived) return;
    const attachmentRefusal = client.isMember ? memberAttachmentRefusal(ownedAttachments) : null;
    if (attachmentRefusal) {
      setComposerNotice(attachmentRefusal);
      return;
    }
    if (ownedAttachments.some((file) => file.native_input &&
      !currentRecorder?.inputs.has(isVideoMediaType(file.media_type) ? 'video' : 'audio'))) {
      setComposerNotice('Choose a model that supports the attached recording.');
      return;
    }

    const [command = '', ...argParts] = authoredRequest.split(/\s+/);
    const args = argParts.join(' ');

    const visit = intakeGenerationRef.current;
    const submitEnded = (id: string) => endedInFlightRef.current.has(id) ||
      cachedTerminalTurn(client.base, sid, id) || settledTurnRow(turnsRef.current, id);

    if (command === '/sessions') {
      setPrompt('');
      onBack();
      return;
    }

    // The gateway refuses a command of a guest, so keep the text here.
    if (client.isMember && /^[/!]/.test(authoredRequest.trimStart()) && command !== '/new-session') {
      setError('Commands are not available to guests of this gateway.');
      return;
    }

    const control = command === '/goal' && args.toLowerCase();
    if (control === 'pause' || control === 'clear') {
      setPrompt('');
      setError(null);
      await client.controlGoal(sid, control).catch((cause: unknown) => {
        if (visit !== intakeGenerationRef.current) return;
        setPrompt(authoredRequest);
        setError((cause as Error).message);
      });
      return;
    }

    if (command === '/new-session') {
      setPrompt('');
      setError(null);
      setRunning(true);
      const attempt =
        newSessionAttemptRef.current?.request === authoredRequest
          ? newSessionAttemptRef.current
          : {
              request: authoredRequest,
              createKey: `companion:${randomUuid()}`,
              turnKey: `companion:${randomUuid()}`,
            };
      newSessionAttemptRef.current = attempt;
      const start = async () => {
        let createdId = attempt.sid;
        if (!createdId) {
          // Start in THIS session's project, as the TUI command does. Without a root,
          // the gateway used its own launch folder, which can be another project.
          const origin = session ?? (await client.session(sid));
          const created = await client.createSession({
            channel: 'web',
            root: projectPath(origin) || undefined,
            ...(origin.project_id && { projectId: origin.project_id }),
            idempotencyKey: attempt.createKey,
          });
          createdId = created.id;
          // The message belongs to the session that the gateway answered with, also on a retry.
          attempt.sid = createdId;
        }
        if (args) await client.submitTurn(createdId, args, { idempotencyKey: attempt.turnKey });
        newSessionAttemptRef.current = null;
        onOpenSession(createdId, true);
      };
      await start().catch((cause: unknown) => {
        setPrompt(request);
        setError((cause as Error).message);
      });
      setRunning(false);
      return;
    }

    const pendingAttachments = ownedAttachments;
    const pendingPastes = pastes;
    const sent: GatewayAttachment[] = pendingAttachments;
    const message = {
      text: authoredRequest, pastes: Array.from(pendingPastes.values()), attachments: pendingAttachments,
    };
    // The gateway can have a message whose answer got lost. The same message goes out with
    // the same key, and the gateway answers with the turn that it has.
    const content = draftContent(message);
    const commentsSent = JSON.stringify(sentComments);
    const last = peekDraftMessage(draftMessageId).attempt;
    const isRepeat = last?.content === content && last.comments === commentsSent;
    const key = isRepeat ? last.key : `companion:${randomUuid()}`;
    const submit = async (onUploadProgress?: (percent: number) => void) => {
      const turn = await client.submitTurn(sid, request, {
        displayRequest, attachments: sent, comments: sentComments, idempotencyKey: key, onUploadProgress,
      }).catch((cause: unknown) => {
        const landed = landedRef.current.get(key);
        if (landed) return landed;
        returnToDraft(draftMessageId, { ...message, attempt: { key, content, comments: commentsSent } });
        throw cause;
      });
      if (isNow && isQueuedSubmission(turn) && runningTurnRef.current && !client.isMember && !isCommandRequest(request)) {
        void client.markQueuedTurn(sid, turn.turn_id, 'next_iteration').catch((cause: unknown) => {
          // A conflict says that the message already left the queue. Else it waits there.
          if (cause instanceof GatewayError && cause.status === 409) return;
          if (visit === intakeGenerationRef.current) setError((cause as Error).message);
        });
      }
      const isEnded = isRepeat && isSettledTurnStatus(turn.status);
      if (isEnded && visit === intakeGenerationRef.current) {
        setComposerNotice('Vis already had this message.');
        subscriptions.refreshSession(sid);
      }
      return { ...turn, isEnded };
    };
    // A queue row shrinks the viewport. At the live edge, follow that resize
    // immediately rather than blocking its correction with a smooth scroll.
    const enqueue = running || runningTurn || queued.length;
    if (enqueue && scrollRef.current && isAtBottom(scrollRef.current)) pinToEnd();
    else setSubmitScrollRequest((request) => request + 1);
    if (enqueue) {
      setAttachments([], pendingAttachments);
      setPrompt('');
      setPastes(new Map());
      setComposerNotice(null);
      setSlashDismissed(false);
      setError(null);
      const previous = runningTurnRef.current;
      const checkAttach = subscriptions.recovery(sid)?.beginSubmit() ?? (() => undefined);
      const standIn: QueuedTurn = {
        turnId: `sending:${++sendingQueuedCountRef.current}`,
        request: authoredRequest,
        preview: displayRequest,
        attachments: sent.map((attachment) => ({
          filename: attachment.filename,
          mediaType: attachment.media_type,
          sizeLabel: '',
        })),
        sending: true,
      };
      const dropStandIn = () => setSendingQueued((current) => current.filter((row) => row.turnId !== standIn.turnId));
      setSendingQueued((current) => [...current, standIn]);
      const send = async () => {
        const submitted = await submit().catch((cause: unknown) => {
          dropStandIn();
          throw cause;
        });
        if (visit !== intakeGenerationRef.current) return;
        if (comments.length) hideComments(comments);
        const queuedId = submitted.turn_id;
        const proof = checkAttach(queuedId);
        // A queued row keeps its stand-in until the gateway's own frame or read names it.
        if (!isQueuedSubmission(submitted) || proof === 'removed' || queueDeltasRef.current.has(queuedId)) dropStandIn();
        else
          setSendingQueued((current) =>
            current.map((row) => (row.turnId === standIn.turnId ? { ...row, boundId: queuedId } : row)),
          );
        if (proof === 'removed' && isQueuedSubmission(submitted)) return;
        rememberSent(queuedId, sent);
        // Keep the AUTHORED shape (raw text, pastes, image bytes) so a cancel can
        // hand it straight back to the composer instead of losing it with the
        // backlog the gateway drops.
        rememberQueued(queuedId, {
          request: authoredRequest,
          attachments: pendingAttachments,
          pastes: pendingPastes,
        });
        // The gateway can start the send instead of queuing it. Do not replace a
        // turn that the stream has already shown, or a rail that changed owners.
        const current = runningTurnRef.current;
        const sameOwner = current === previous || (!!previous?.id && current?.id === previous.id);
        if (!isQueuedSubmission(submitted) && sameOwner && current?.id !== queuedId && !proof
          && !submitted.isEnded && !submitEnded(queuedId)) {
          setRunning(true);
          const started: RunningTurn = {
            id: queuedId,
            request: displayRequest,
            startedAt: Date.now(),
            status: 'running',
            attachments: sent.length ? sent : undefined,
          };
          runningTurnRef.current = started;
          setRunningTurn(started);
        }
        if (composerRef.current?.value === '' && !attachmentsRef.current.length) {
          imageCounterRef.current = 0;
          recordComposerDraft('');
        }
      };
      await send().catch((cause: unknown) => {
        if (visit !== intakeGenerationRef.current) return;
        showSendRefusal(cause);
        requestAnimationFrame(() => composerRef.current?.focus());
      }).finally(() => checkAttach());
      return;
    }

    setAttachments([], pendingAttachments);
    setPrompt('');
    setPastes(new Map());
    setComposerNotice(null);
    setSlashDismissed(false);
    setError(null);
    setRunning(true);
    // Mirrored into the ref in the same breath. The ref is what every async
    // path — `settle`, the reconcile tick, the liveness probe — reads to know
    // WHICH turn is on the rail, and leaving it behind is how a terminal frame
    // for the PREVIOUS turn reached a screen whose ref still said nothing was
    // live at all.
    setHidePendingPrompt(false);
    let optimistic: RunningTurn = {
      request: displayRequest,
      startedAt: Date.now(),
      status: 'running',
      attachments: sent.length ? sent : undefined,
    };
    runningTurnRef.current = optimistic;
    setRunningTurn(optimistic);

    const checkAttach = subscriptions.recovery(sid)?.beginSubmit() ?? (() => undefined);
    if (!submitsInFlightRef.current) endedInFlightRef.current.clear();
    submitsInFlightRef.current += 1;
    await submit((percent) => updateRunningTurn((turn) => {
      if (turn !== optimistic || turn.upload?.percent === percent) return turn;
      optimistic = { ...turn, upload: { percent } };
      return optimistic;
    }))
      .then((submitted) => {
        if (visit !== intakeGenerationRef.current) return;
        if (comments.length) hideComments(comments);
        const submittedId = submitted.turn_id;
        const proof = checkAttach(submittedId);
        if (proof !== 'removed') rememberSent(submittedId, sent);
        if (isQueuedSubmission(submitted)) {
          // The gateway QUEUED us: a turn started between our liveness read and this
          // POST (another channel, or a queued row draining). A queued message is
          // the tray's alone, so the optimistic bubble goes — left up it showed the
          // message as SENT while the same text sat in the tray, on top of a rail it
          // had already taken from the turn actually running.
          if (proof !== 'removed') {
            rememberQueued(submittedId, {
              request: authoredRequest,
              attachments: pendingAttachments,
              pastes: pendingPastes,
            });
          }
          if (runningTurnRef.current === optimistic) {
            updateRunningTurn(() => null);
            setRunning(false);
          }
        } else if (runningTurnRef.current === optimistic) {
          // Only the optimistic rail belongs to the reply. A live frame owns its ID.
          const ended = submitted.isEnded || !!submitEnded(submittedId);
          updateRunningTurn(() => ended ? null : { ...optimistic, id: submittedId, upload: undefined });
          setRunning(!ended);
        }
        if (composerRef.current?.value === '' && !attachmentsRef.current.length) {
          imageCounterRef.current = 0;
          recordComposerDraft('');
        }
      })
      .catch((cause: unknown) => {
        if (runningTurnRef.current === optimistic) {
          setRunning(false);
          updateRunningTurn(() => null);
        }
        if (visit !== intakeGenerationRef.current) return;
        showSendRefusal(cause);
        requestAnimationFrame(() => composerRef.current?.focus());
      }).finally(() => {
        checkAttach();
        submitsInFlightRef.current -= 1;
      });
  }

  // Cancel is "stop", not "stop and then run the rest": the gateway terminally drops
  // every turn queued BEFORE a user cancel and mirrors each drop back as a
  // `turn.queued.deleted` with reason `cancelled`. `restoreCancelledQueued` is the
  // ONE place that puts those words back in the composer; the local pass below only
  // gets there first (and carries this device's pastes and image bytes).
  /** True when a queued row has files whose bytes this client does not have. */
  const lacksFiles = (row: QueuedTurn) =>
    row.attachments.length > 0 && !authoredQueueRef.current.has(row.turnId) &&
    !client.cachedSentAttachments(sid, row.turnId)?.length;

  async function cancel() {
    // One stop is one stop. A second press (button re-tap, Escape) while the
    // request is in flight would re-announce a state the transcript is already
    // showing as "Vis is cancelling".
    if (runningTurnRef.current?.cancelling) return;
    // Snapshot BEFORE the request: every row queued from here on is the opposite
    // intent ("stop that, run THIS"), survives the drop server-side and drains on
    // its own — stealing it into the composer would send it twice.
    const backlog = queued;

    updateRunningTurn((turn) => {
      const next = turn ? { ...turn, cancelling: true, progress: undefined } : turn;
      return next;
    });
    const stop = async () => {
      // The gateway drops the files of these rows with the stop. Ask for them first, and do
      // not wait: the frame of each dropped row takes the answer.
      for (const row of backlog.filter(lacksFiles)) {
        void client.fetchTurnAttachments(sid, row.turnId).catch(() => undefined);
      }
      // Prefer the id-addressed route: the turn id every channel learns from
      // `turn.started` needs no ownership proof, and it survives a reload that
      // forgot which correlation id this client submitted under.
      const liveTid = runningTurnRef.current?.id;
      const outcome = liveTid
        ? await client.cancelTurn(sid, liveTid)
        : await client.cancelCurrentTurn(sid);
      if (outcome && 'accepted' in outcome && outcome.accepted === false) {
        updateRunningTurn((turn) => {
          if (!turn || turn.id !== liveTid) return turn;
          const next = { ...turn, cancelling: false };
          return next;
        });
        subscriptions.refreshSession(sid);
        return;
      }
      // The gateway dropped these rows when it accepted the stop. Take them out of the
      // tray with their text, so the words never show in two places at once. A row
      // whose files this client did not have comes back through the
      // `turn.queued.deleted` frame instead, which names the files.
      const restored = new Set(backlog.map((row) => row.turnId));
      for (const row of backlog) {
        if (!lacksFiles(row)) restoreCancelledQueued(row.turnId, row.request);
        noteQueueDelta(row.turnId, null);
      }
      if (restored.size) setQueued((current) => current.filter((item) => !restored.has(item.turnId)));
      requestAnimationFrame(() => composerRef.current?.focus());
    };
    await stop().catch((cause: unknown) => {
      // The stop never landed, so the affordance has to come back.
      updateRunningTurn((turn) => {
        const next = turn ? { ...turn, cancelling: false } : turn;
        return next;
      });
      setError((cause as Error).message);
    });
  }

  useEffect(() => {
    cancelRef.current = () => void cancel();
  });

  return { unarchive, send, cancel };
}

export function useStopShortcut({
  conversation: { session },
  turnState: { running },
  readStatus: { isActive },
  submissionState: { cancelRef },
}: Pick<SessionParts, 'conversation' | 'turnState' | 'readStatus' | 'submissionState'>) {
  // ESCAPE STOPS THE TURN ONLY WHEN NOTHING ABOVE THE SCREEN WANTS IT. Reported: Escape
  // in the session search, opened while a turn ran, stopped the turn and left the dialog
  // open. A dialog, a sheet or an opened artifact owns the key while it is up, and so
  // does a control that already answered it, such as a picker or the composer's menus.
  // The layer is read in the capture phase, as the key arrives, because a dialog's own
  // listener can take the dialog down before this one runs.
  // A subagent session has no stop: the stop of its leader also stops it.
  const stopsTurn = running && session?.agent?.role !== 'subagent';
  useEffect(() => {
    if (!isActive || !stopsTurn) return;
    let forLayer: KeyboardEvent | null = null;
    const onKeyArrives = (event: KeyboardEvent) => {
      forLayer = event.key === 'Escape' && isLayerUp() ? event : null;
    };
    const onKeyDown = (event: KeyboardEvent) => {
      if (event.key !== 'Escape' || event.defaultPrevented || event === forLayer) return;
      event.preventDefault();
      cancelRef.current();
    };
    window.addEventListener('keydown', onKeyArrives, true);
    window.addEventListener('keydown', onKeyDown);
    return () => {
      window.removeEventListener('keydown', onKeyArrives, true);
      window.removeEventListener('keydown', onKeyDown);
    };
  }, [stopsTurn, isActive, cancelRef]);
}
