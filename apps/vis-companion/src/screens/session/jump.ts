import {
  type KeyboardEvent as ReactKeyboardEvent, useCallback, useEffect, useEffectEvent, useImperativeHandle,
  useLayoutEffect, useRef,
} from 'react';
import { readerOwnsScroll, releaseReaderScroll } from '../../lib/reader-gesture';
import { bottomOf } from '../../lib/reading-position';
import { glideTo } from '../../lib/scroll-glide';
import {
  clearTranscriptHit as unpaintTranscriptHit, holdTranscriptHit, revealRenderedHit, type TranscriptHit,
} from '../../lib/transcript-hit';
import { JUMP_MARGIN, transcriptRows as rowsOfColumn } from '../../lib/transcript-outline';
import { placeLine } from '../../lib/transcript-place';
import type { TranscriptTurn } from '../../lib/types';
import { seatScroller } from '../../lib/viewport';
import type { SessionParts } from './model';
import { INITIAL_VISIBLE_TURNS, OPENING_RAMP_MAX_MS } from './reading';
import { isRunningRow } from './turn-data';

export function useTranscriptJump({
  route: { client, sid, ref },
  conversation: { session, setTurns, turns },
  sessionNotices: { setError },
  turnState: { loading },
  transcriptWindow: { visibleTurnCount, setVisibleTurnCount, hydratedTurnCount, setHydratedTurnCount },
  historyOffset: { earlierRemaining, setEarlierRemaining },
  historyRequest: { loadingEarlier, setLoadingEarlier, earlierSidRef },
  followState: {
    jumpPagingRef, outlineLandingRef, scrollAnchorRef, scrollRef, outlineGlidingRef, transcriptRef,
    disclosureScrollFrameRef, followingRef,
  },
  readingPlace: {
    restoring, setReadingPlace, jumpTarget, setJumpTarget, setSearchHit, initialScrollPendingRef,
  },
  sessionVisit: { changingVisit },
  transcriptFollow: {
    syncJump, correctedTopRef, seenTopRef, seenBottomRef, pinToEnd, jumpToEndRef, releasePin,
  },
  scrollAnchors: { captureScrollAnchor },
  transcriptHistory: { proveHistory, recoverTraces },
  openingPrefix: { openingPrefix },
  sessionEvents: { transcriptProofSignal },
  openingWindow: { openingReady },
  visibleTurns: { runningTurnId, paintableTurns, windowedTurns, pinnedIndex },
  earlierTurns: { anchorPrepend },
}: Pick<SessionParts,
  'route' | 'conversation' | 'sessionNotices' | 'turnState' | 'transcriptWindow' | 'historyOffset' |
  'historyRequest' | 'followState' | 'readingPlace' | 'sessionVisit' | 'transcriptFollow' |
  'scrollAnchors' | 'transcriptHistory' | 'openingPrefix' | 'sessionEvents' | 'openingWindow' |
  'visibleTurns' | 'earlierTurns'
>) {
  // THE OUTLINE'S JUMP (Blockether/vis#316). The turn can be anywhere in the session:
  // on screen, held outside the render window, or still on the gateway. The target
  // waits until the layout effect below finds its row mounted, and then puts it at
  // the top of the transcript. A turn still on the gateway is paged in first.
  const revealRef = useRef<{ hit: TranscriptHit; done: (found: boolean) => void; stop: AbortController } | null>(null);
  const feedFocusRef = useRef<string | null>(null);
  // Reads only refs and state setters, so one function serves every render.
  const cancelSearchReveal = useCallback(() => {
    const pending = revealRef.current;
    if (!pending) return;
    revealRef.current = null;
    pending.stop.abort();
    pending.done(false);
    if (jumpPagingRef.current?.id === pending.hit.turnId) jumpPagingRef.current = null;
    setJumpTarget((current) => current === pending.hit.turnId ? null : current);
    setSearchHit(null);
  }, [jumpPagingRef, setJumpTarget, setSearchHit]);
  const clearTranscriptHit = useCallback(() => {
    cancelSearchReveal();
    setSearchHit(null);
    unpaintTranscriptHit();
  }, [cancelSearchReveal, setSearchHit]);
  useEffect(() => () => {
    const pending = revealRef.current;
    revealRef.current = null;
    pending?.stop.abort();
    pending?.done(false);
    unpaintTranscriptHit();
  }, [sid]);
  // The turn a jump glides to. Its chunk stays mounted until the glide ends, or the
  // chunk empties as the band leaves it behind and the glide loses its row.
  const glidingRowRef = useRef<HTMLElement | null>(null);
  // Stops listening for the end of the last jump's glide.
  const stopJumpGlideRef = useRef<(() => void) | null>(null);
  useEffect(() => () => stopJumpGlideRef.current?.(), []);
  // A missing turn or a stalled read must never trap the reader behind the sheet.
  useEffect(() => {
    if (!restoring) return;
    const timer = window.setTimeout(() => {
      jumpPagingRef.current = null;
      setJumpTarget(null);
      setReadingPlace(null);
      pinToEnd();
    }, 5000);
    return () => window.clearTimeout(timer);
  }, [restoring, pinToEnd, jumpPagingRef, setJumpTarget, setReadingPlace]);
  const jumpToTurn = (id: string, index: number, intent?: 'reveal' | 'focus') => {
    setReadingPlace(null);
    releasePin();
    releaseReaderScroll();
    if (disclosureScrollFrameRef.current !== null) {
      window.cancelAnimationFrame(disclosureScrollFrameRef.current);
      disclosureScrollFrameRef.current = null;
    }
    if (intent !== 'reveal') clearTranscriptHit();
    if (intent !== 'focus') feedFocusRef.current = null;
    jumpPagingRef.current = { id, index, attempted: false };
    setJumpTarget(id);
  };
  const readJumpPage = useEffectEvent((id: string, index: number) => {
    setLoadingEarlier(true);
    const paging = jumpPagingRef.current;
    const signal = transcriptProofSignal.current;
    void (async () => {
      let older: TranscriptTurn[] | null = null;
      // Ask for one page that reaches the turn. The byte cap of the gateway can send
      // fewer turns, so ask again until the turn is held or no page moves the window.
      for (let remaining = earlierRemaining; remaining > 0; ) {
        const limit = Math.max(INITIAL_VISIBLE_TURNS, remaining - index);
        const page = await client.transcriptEarlier(sid, signal, limit);
        if (!page || signal?.aborted) break;
        older = page;
        const left = client.transcriptWindow(sid).offset;
        if (left >= remaining || page.some((turn) => turn.turn_id === id)) break;
        remaining = left;
      }
      if (!older || signal?.aborted || earlierSidRef.current !== sid) return false;
      anchorPrepend();
      proveHistory(older);
      setTurns(older);
      if (signal) void recoverTraces(older, signal);
      setEarlierRemaining(client.transcriptWindow(sid).offset);
      return older.some((turn) => turn.turn_id === id);
    })()
      .catch((cause: unknown) => {
        if (!signal?.aborted) setError((cause as Error).message);
        return false;
      })
      .then((found) => {
        if (found || !paging || jumpPagingRef.current !== paging) return;
        if (revealRef.current?.hit.turnId === id) cancelSearchReveal();
        jumpPagingRef.current = null;
        setJumpTarget((current) => current === id ? null : current);
      })
      .finally(() => setLoadingEarlier(false));
  });
  // Pages in and mounts the turn, opens the part that holds the hit, seats the
  // first match and paints it. Resolves false when the text is not in the turn.
  const revealTranscriptHit = (hit: TranscriptHit) => {
    clearTranscriptHit();
    return new Promise<boolean>((done) => {
      revealRef.current = { hit, done, stop: new AbortController() };
      setSearchHit({ id: hit.turnId, pending: true });
      jumpToTurn(hit.turnId, hit.turnPosition ?? 0, 'reveal');
    });
  };
  useImperativeHandle(ref, () => ({ clearHit: clearTranscriptHit, revealHit: revealTranscriptHit }));

  function handleFeedKey(event: ReactKeyboardEvent<HTMLDivElement>) {
    const target = event.target;
    if (!(target instanceof Element) || target.closest('input,textarea,select,[contenteditable=true]') ||
      event.altKey || event.shiftKey || event.ctrlKey || event.metaKey || event.defaultPrevented) return;
    const step = event.key === 'PageDown' ? 1 : event.key === 'PageUp' ? -1 : 0;
    if (!step) return;
    const row = target.closest<HTMLElement>('[data-turn-id]');
    if (!row) return;
    const index = row.dataset.turnId === runningTurnId
      ? paintableTurns.length : paintableTurns.findIndex((turn) => turn.turn_id === row.dataset.turnId);
    if (index < 0) return;
    const next = index + step;
    const id = paintableTurns[next]?.turn_id ?? (next === paintableTurns.length ? runningTurnId : null);
    if (!id) {
      if (next !== -1 || earlierRemaining <= 0) return;
      event.preventDefault();
      const position = earlierRemaining - 1;
      const signal = transcriptProofSignal.current;
      void client.forkPoints(sid, signal).then((points) => {
        const prior = points[position]?.turn_id;
        if (!prior || signal?.aborted || !row.contains(document.activeElement)) return;
        feedFocusRef.current = prior;
        jumpToTurn(prior, position, 'focus');
      }).catch(() => {});
      return;
    }
    event.preventDefault();
    feedFocusRef.current = id;
    jumpToTurn(id, Math.max(0, next + earlierRemaining), 'focus');
  }

  const jumpIndex = jumpTarget ? pinnedIndex : -1;
  // Mount every row down from the target before measuring its position.
  if (!changingVisit && jumpTarget && (jumpIndex >= 0 || runningTurnId === jumpTarget) && (!restoring || openingReady)) {
    const need = Math.max(jumpIndex < 0 ? 0 : windowedTurns - jumpIndex,
      restoring ? Math.min(visibleTurnCount, windowedTurns) : 0);
    if (visibleTurnCount < need) setVisibleTurnCount(need);
    if (hydratedTurnCount < need) setHydratedTurnCount(need);
  }
  useLayoutEffect(() => {
    if (restoring && !openingReady) return;
    if (!jumpTarget) {
      if (restoring && jumpPagingRef.current?.id !== restoring.id && !initialScrollPendingRef.current && !loading && !loadingEarlier && turns.length) {
        setReadingPlace(null);
        pinToEnd();
      }
      return;
    }
    const index = jumpIndex;
    // The transcript can arrive before the live row and its stored steps.
    if (restoring?.id === jumpTarget) {
      if (openingPrefix?.sid === sid && openingPrefix.tid === jumpTarget) return;
      if (!runningTurnId && (session?.current_turn_id === jumpTarget ||
          turns.some((turn) => turn.turn_id === jumpTarget && isRunningRow(turn)))) return;
    }
    if (index < 0 && runningTurnId !== jumpTarget) {
      // Not held yet: wait while a page is on its way, and give up when none is.
      if (!loading && !loadingEarlier) queueMicrotask(() => {
        const pending = jumpPagingRef.current;
        if (pending?.id !== jumpTarget || pending.attempted) return;
        if (earlierRemaining > 0) {
          pending.attempted = true;
          readJumpPage(pending.id, pending.index);
          return;
        }
        jumpPagingRef.current = null;
        if (revealRef.current?.hit.turnId === jumpTarget) cancelSearchReveal();
        setJumpTarget((current) => current === jumpTarget ? null : current);
      });
      return;
    }
    const viewport = scrollRef.current;
    const row = rowsOfColumn(transcriptRef.current).find((child) => child.dataset.turnId === jumpTarget);
    if (!viewport || !row) {
      setJumpTarget(null);
      if (revealRef.current?.hit.turnId === jumpTarget) queueMicrotask(cancelSearchReveal);
      return;
    }
    if (restoring?.id === jumpTarget) {
      const seat = () => {
        if (!row.isConnected || followingRef.current) return false;
        const { el, offset } = placeLine(row, restoring);
        const top = viewport.scrollTop + el.getBoundingClientRect().top - viewport.getBoundingClientRect().top - offset;
        seatScroller(viewport, Math.max(0, Math.min(top, bottomOf(viewport))));
        correctedTopRef.current = seenTopRef.current = viewport.scrollTop;
        seenBottomRef.current = bottomOf(viewport);
        scrollAnchorRef.current = { el, offset, top: viewport.scrollTop, below: [] };
        syncJump();
        return Math.abs(viewport.scrollTop - top) < 1 && (!restoring.step || el !== row);
      };
      followingRef.current = false;
      // The row may be present while its saved step is still outside the
      // mounted tail. Keep the chunk pinned until the step can be placed.
      let frame = 0;
      const start = performance.now();
      const place = () => {
        if (!seat() && performance.now() - start < OPENING_RAMP_MAX_MS) {
          frame = window.requestAnimationFrame(place);
          return;
        }
        outlineLandingRef.current = { seat, expires: Date.now() + 2000 };
        setJumpTarget(null);
        setReadingPlace(null);
      };
      place();
      return () => window.cancelAnimationFrame(frame);
    }
    const pending = revealRef.current;
    if (pending?.hit.turnId === jumpTarget) {
      stopJumpGlideRef.current?.();
      outlineGlidingRef.current = false;
      queueMicrotask(() => {
        const { signal } = pending.stop;
        if (signal.aborted) return;
        glidingRowRef.current = null;
        setJumpTarget((target) => target === jumpTarget ? null : target);
        void revealRenderedHit(row, pending.hit, signal).then((ranges) => {
          if (signal.aborted || revealRef.current !== pending) return;
          revealRef.current = null;
          setSearchHit(ranges.length ? { id: jumpTarget, pending: false } : null);
          if (!ranges.length) return pending.done(false);
          if (disclosureScrollFrameRef.current !== null) {
            window.cancelAnimationFrame(disclosureScrollFrameRef.current);
            disclosureScrollFrameRef.current = null;
          }
          followingRef.current = false;
          scrollAnchorRef.current = null;
          const active = holdTranscriptHit(row, pending.hit, ranges) ?? ranges[0];
          seatScroller(viewport, viewport.scrollTop + active.getBoundingClientRect().top -
            viewport.getBoundingClientRect().top - JUMP_MARGIN);
          correctedTopRef.current = -1;
          captureScrollAnchor();
          correctedTopRef.current = viewport.scrollTop;
          syncJump();
          pending.done(true);
        }, () => {
          if (revealRef.current === pending) cancelSearchReveal();
        });
      });
      return;
    }
    if (feedFocusRef.current === jumpTarget) {
      feedFocusRef.current = null;
      // Only a feed key rings its row (`index.css`); a click or Tab must not.
      row.dataset.feedFocus = '';
      row.focus({ preventScroll: true });
    }
    if (glidingRowRef.current === row) return;
    glidingRowRef.current = row;
    followingRef.current = false;
    scrollAnchorRef.current = null;
    const lineOf = () =>
      viewport.scrollTop + row.getBoundingClientRect().top - viewport.getBoundingClientRect().top - JUMP_MARGIN;
    stopJumpGlideRef.current?.();
    outlineGlidingRef.current = true;
    stopJumpGlideRef.current = glideTo(viewport, lineOf, () => {
      stopJumpGlideRef.current = null;
      outlineGlidingRef.current = false;
      glidingRowRef.current = null;
      setJumpTarget((target) => target === jumpTarget ? null : target);
      if (!row.isConnected) return;
      // A replacement may change the line while the native glide is moving.
      // Re-read the live row, not the height that stood in for it before mount.
      const seat = () => {
        if (!row.isConnected) return;
        const end = viewport.scrollHeight - viewport.clientHeight;
        const requested = lineOf();
        const line = Math.max(0, Math.min(requested, end));
        jumpToEndRef.current = requested >= end &&
          (jumpTarget === runningTurnId || (!runningTurnId && index === paintableTurns.length - 1));
        if (Math.abs(viewport.scrollTop - line) >= 0.5) seatScroller(viewport, line);
        scrollAnchorRef.current = {
          el: row,
          offset: row.getBoundingClientRect().top - viewport.getBoundingClientRect().top,
          top: viewport.scrollTop,
          below: [],
        };
        correctedTopRef.current = viewport.scrollTop;
        syncJump();
      };
      if (!readerOwnsScroll()) {
        // WebKit can deliver a new layout one frame after the programmatic scroll.
        // The target, not that transient scroll position, owns the short landing.
        outlineLandingRef.current = { seat, expires: Date.now() + 1_000 };
        seat();
      }
    });
  }, [
    jumpTarget, jumpIndex, openingReady, openingPrefix, session?.current_turn_id, sid, turns,
    restoring, pinToEnd, paintableTurns, windowedTurns, runningTurnId, loading, loadingEarlier,
    earlierRemaining, visibleTurnCount, hydratedTurnCount, captureScrollAnchor, syncJump, cancelSearchReveal,
    jumpPagingRef, initialScrollPendingRef, setReadingPlace, setJumpTarget, scrollRef,
    transcriptRef, followingRef, correctedTopRef, seenTopRef, seenBottomRef, scrollAnchorRef,
    outlineLandingRef, outlineGlidingRef, setSearchHit, disclosureScrollFrameRef, jumpToEndRef,
  ]);

  return { revealTranscriptHit, handleFeedKey, jumpToTurn };
}
