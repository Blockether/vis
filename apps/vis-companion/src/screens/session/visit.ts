import { useEffect, useLayoutEffect, useState } from 'react';
import { peekDraftMessage } from '../../lib/draft-messages';
import { FIRST_PAINT_TURNS } from '../../lib/gateway';
import { shellHost } from '../../lib/host';
import { releaseReaderScroll } from '../../lib/reader-gesture';
import { speechOutput } from '../../lib/speech';
import { dropOverlayHandovers } from '../../lib/sticky-overlay';
import { readPlace } from '../../lib/transcript-place';
import type { SessionParts } from './model';
import { INITIAL_VISIBLE_TURNS } from './reading';
import { seedRunningTurn } from './turn-data';

export function useSessionVisit({
  route: { client, sid, isMade, fresh },
  conversation: { setSession, setTurns, turns, setTurnsFresh, draftMessageId },
  draft: {
    composerRef, setAttachmentsSnapshot, attachmentsRef, imageCounterRef, suggestion, setPrediction,
    setPromptSnapshot, setReadyDraft,
  },
  sessionNotices: { setError },
  modelPreferences: { setModelPref, modelPrefRevisionRef, setRouterOpen },
  turnState: {
    setLoading, setRunning, runningTurn, setRunningTurn, setTranscript, setAttachmentCache, turnsRef,
  },
  turnQueue: {
    setQueued, queueDeltasRef, queueOrderRef, setQueueMove, setSendingQueued, setDrained, setQueuePaused,
  },
  transcriptWindow: {
    setShowJump, setRemainingMessages, setHandedOverRowId, setVisibleTurnCount, setHydratedTurnCount,
  },
  historyOffset: { setEarlierRemaining },
  historyRequest: { setLoadingEarlier, setEarlierFailed, setEarlierRetry, resetHistoryRequest },
  draftAttachments: { setPastes, setEditingPaste, setComposerNotice, pasteCounterRef },
  voiceState: {
    setVoicePhase, setVoicePreview, readingRef, voiceAcquisitionRef, voiceHandoffRef, voiceVisitRef,
    setVoiceRequested, shelveRecording, pendingVoiceRef, setVoiceFailures, setLiveVoiceRequest,
  },
  followState: {
    outlineLandingRef, scrollAnchorRef, followingRef, showJumpRef, remainingMessagesRef, ballastRef,
  },
  runningTurnState: { runningTurnRef, runningTurnSidRef },
  readingPlace: {
    placeKey, setReadingPlace, setJumpTarget, setSearchHit, initialScrollPendingRef, placedVisitRef,
    setOpeningAtEnd,
  },
  responseSettings: { setDefaultPref },
}: Pick<SessionParts,
  'route' | 'conversation' | 'draft' | 'sessionNotices' | 'modelPreferences' | 'turnState' |
  'turnQueue' | 'transcriptWindow' | 'historyOffset' | 'historyRequest' | 'draftAttachments' |
  'voiceState' | 'followState' | 'runningTurnState' | 'readingPlace' | 'responseSettings'
>) {
  // Mirror the latest render values for async callbacks. Written in an effect so
  // render itself stays pure.
  useEffect(() => {
    turnsRef.current = turns;
  });


  // Keep the last painted bubble in memory until a new snapshot replaces it.
  useEffect(() => {
    if (runningTurnSidRef.current !== sid) return;
    client.rememberRunningTurn(sid, runningTurn);
  }, [client, sid, runningTurn, runningTurnSidRef]);

  // Clear transient state before painting the next visit.
  const [visitState, setVisitState] = useState({ draftMessageId, fresh });
  const changingVisit = visitState.draftMessageId !== draftMessageId || visitState.fresh !== fresh;
  if (changingVisit) {
    setVisitState({ draftMessageId, fresh });
    if (visitState.draftMessageId !== draftMessageId) {
      setReadyDraft(undefined);
      // A request starts voice at once. A kept one would open the microphone on return.
      setLiveVoiceRequest({ sid, count: 0 });
    }
    setSendingQueued([]);
    setDrained(undefined);
    setError(null);
    setQueuePaused(null);
    setVoicePreview('');
    setVoicePhase('idle');
    setVoiceRequested(false);
    setVoiceFailures(0);
    setEarlierRetry(null);
    setQueueMove(null);
    setComposerNotice(null);
    const savedPlace = fresh ? null : readPlace(placeKey);
    setJumpTarget(savedPlace?.id ?? null);
    setSearchHit(null);
    const cached = client.cachedTranscript(sid);
    const seed = seedRunningTurn(client, sid);
    const draft = peekDraftMessage(draftMessageId);
    setTurns(cached ?? []);
    setAttachmentCache((held) => ({ ...held, recent: new Map(), metadata: new Map() }));
    setTurnsFresh(false);
    setEarlierRemaining(client.transcriptWindow(sid).offset);
    setLoadingEarlier(false);
    setEarlierFailed(false);
    setRunningTurn(seed);
    setRunning(seed?.status === 'running');
    setTranscript(client.sessionTranscript(sid).state);
    setQueued(client.cachedQueuedTurns(sid) ?? []);
    setSession(client.cachedSession(sid));
    setAttachmentsSnapshot([...draft.attachments]);
    setPastes(new Map(draft.pastes.map((paste) => [paste.id, paste])));
    setEditingPaste(null);
    setLoading(!fresh && !client.holdsTranscript(sid));
    setReadingPlace(savedPlace);
    setOpeningAtEnd(!fresh && !savedPlace);
    setVisibleTurnCount(INITIAL_VISIBLE_TURNS);
    setHydratedTurnCount(FIRST_PAINT_TURNS);
    setShowJump(false);
    setRemainingMessages(0);
    setHandedOverRowId('');
    setRouterOpen(false);
    setModelPref(client.cachedSessionModel(sid));
    setDefaultPref(client.cachedDefaultModel(sid));
    if (visitState.draftMessageId !== draftMessageId) {
      setPromptSnapshot(draft.text);
      setPrediction(suggestion?.text ?? '');
    }
  }

  // Switching session identity resets this screen's whole view state. React's
  // alternative is remounting via `key`, which would also tear down the live SSE
  // subscription mid-stream, so the reset stays explicit here.
  useLayoutEffect(() => {
    const visit = `${sid}\u0000${String(fresh)}\u0000${draftMessageId}`;
    const isNewVisit = placedVisitRef.current !== visit;
    placedVisitRef.current = visit;
    // A gesture belongs to the scroller it moved, never the session replacing it.
    releaseReaderScroll();
    // An artifact overlay only hands itself over to the row that replaces it as a
    // turn settles. Changing session is not that: nothing here may re-open.
    dropOverlayHandovers();
    voiceVisitRef.current++;
    if (voiceAcquisitionRef.current) voiceAcquisitionRef.current.cancelled = true;
    voiceHandoffRef.current = null;
    shelveRecording(false);
    pendingVoiceRef.current = null;
    resetHistoryRequest(sid);
    // Re-entering a session that is STILL streaming keeps its bubble: dropping it
    // here is what made the reader land on the previous turn's ending and wait for
    // a snapshot before the in-flight answer came back.
    const seed = seedRunningTurn(client, sid);
    queueDeltasRef.current.clear();
    queueOrderRef.current = null;
    runningTurnRef.current = seed ?? null;
    runningTurnSidRef.current = sid;
    const draft = peekDraftMessage(draftMessageId);
    attachmentsRef.current = [...draft.attachments];
    pasteCounterRef.current = draft.counter;
    imageCounterRef.current = draft.imageCounter ?? 0;
    readingRef.current = null;
    speechOutput.stop();
    modelPrefRevisionRef.current += 1;
    // A replay of this effect must not re-arm the opening pin after placement.
    if (isNewVisit) {
      outlineLandingRef.current = null;
      scrollAnchorRef.current = null;
      if (ballastRef.current) ballastRef.current.style.height = '';
      followingRef.current = true;
      initialScrollPendingRef.current = !fresh;
      showJumpRef.current = false;
      remainingMessagesRef.current = 0;
    }
  }, [
    sid, fresh, draftMessageId, client, shelveRecording, placedVisitRef, voiceVisitRef,
    voiceAcquisitionRef, voiceHandoffRef, pendingVoiceRef, resetHistoryRequest,
    queueDeltasRef, queueOrderRef, runningTurnRef,
    runningTurnSidRef, attachmentsRef, pasteCounterRef, imageCounterRef, readingRef,
    modelPrefRevisionRef, outlineLandingRef, scrollAnchorRef, ballastRef, followingRef,
    initialScrollPendingRef, showJumpRef, remainingMessagesRef,
  ]);

  // A session the person just made opens ready to type in. Only where a keyboard
  // is already on screen: on a phone, the focus raises the virtual keyboard. The
  // Android and iOS apps never focus: a mouse or a trackpad can make them report a
  // fine pointer.
  useEffect(() => {
    if (!isMade || shellHost() === 'native' || window.matchMedia?.('(pointer: coarse)').matches) return;
    composerRef.current?.focus({ preventScroll: true });
  }, [sid, isMade, composerRef]);

  return { changingVisit };
}
