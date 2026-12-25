import { useCallback, useEffect, useLayoutEffect, useRef } from 'react';
import { readerMayBeScrolling, readerOwnsScroll, scrollInMotion } from '../../lib/reader-gesture';
import {
  bottomOf, followEnd, heightSettler, isAtBottom, isCorrectionEcho, messagesBelow, shouldOfferLatest,
} from '../../lib/reading-position';
import { EndFollow } from '../../lib/end-follow';
import { wantsLiveMotion } from '../../lib/live-motion';
import { glideTo } from '../../lib/scroll-glide';
import { holdWidthWhileResizing } from '../../lib/settled-width';
import {
  applyScrollAnchor, applyScrollAnchorGrowth, ballastHeight, isViewportRotating, onViewportRotation,
  resizeBallast, scrollAnchorFor, seatScroller, shiftScroller,
} from '../../lib/viewport';
import { onWake } from '../../lib/wake';
import type { SessionParts } from './model';
import { ballastRoomFor } from './reading';

// How often the jump button counts the messages below the reader while it shows. The
// count reads each turn below the fold, so its cost grows with the distance from the end.
// Measured on a 3 900-step session: counted in each frame, it was the largest cost of
// the scroll handler.
const JUMP_COUNT_INTERVAL_MS = 200;

// How long a following reader is carried across a HANDOVER. The running-turn bubble
// leaving and its persisted row arriving is ONE transaction spread over frames: the
// row's own pixels — markdown, highlighted code, images — land after the swap has
// committed. A transcript still resizing this long afterwards is a stream, not a
// swap, and the observers own it again.
const HANDOVER_FOLLOW_MAX_MS = 1_500;

export function useTranscriptFollow({
  transcriptWindow: { setShowJump, setRemainingMessages },
  followState: {
    outlineLandingRef, scrollAnchorRef, scrollRef, outlineGlidingRef, transcriptRef, submitScrollRequest,
    submitScrollActiveRef, rotationRestorePendingRef, followingRef, showJumpRef, remainingMessagesRef,
    ballastRef,
  },
}: Pick<SessionParts, 'transcriptWindow' | 'followState'>) {
  // Keep the existing offer behavior, but measure the number of message bubbles
  // below the viewport whenever scroll, growth, or layout changes its geometry.
  const jumpCountTimerRef = useRef<number | null>(null);
  const countRemaining = useCallback(() => {
    jumpCountTimerRef.current = null;
    const viewport = scrollRef.current;
    const remaining =
      viewport && showJumpRef.current ? messagesBelow(viewport, transcriptRef.current) : 0;
    if (remainingMessagesRef.current === remaining) return;
    remainingMessagesRef.current = remaining;
    setRemainingMessages(remaining);
  }, [scrollRef, showJumpRef, transcriptRef, remainingMessagesRef, setRemainingMessages]);
  useEffect(
    () => () => {
      if (jumpCountTimerRef.current !== null) window.clearTimeout(jumpCountTimerRef.current);
    },
    [],
  );
  // The offer is one comparison and follows each frame. The count is not: the button
  // gets it when it appears, and then once in each `JUMP_COUNT_INTERVAL_MS`.
  const syncJump = useCallback(() => {
    const viewport = scrollRef.current;
    const offer = shouldOfferLatest(viewport, followingRef.current);
    const appeared = offer && !showJumpRef.current;
    if (showJumpRef.current !== offer) {
      showJumpRef.current = offer;
      setShowJump(offer);
    }
    if (!offer || appeared) {
      if (jumpCountTimerRef.current !== null) window.clearTimeout(jumpCountTimerRef.current);
      countRemaining();
    } else if (jumpCountTimerRef.current === null) {
      jumpCountTimerRef.current = window.setTimeout(countRemaining, JUMP_COUNT_INTERVAL_MS);
    }
  }, [countRemaining, scrollRef, followingRef, showJumpRef, setShowJump]);

  // Where the corrector last left `scrollTop`. Every correction below records it,
  // because a scroll event that finds the scroller on this pixel is the echo of
  // that correction and carries no reader intent at all.
  const correctedTopRef = useRef(-1);
  // Where `handleScroll` last SAW the scroller. A scroll event that finds it on
  // this pixel reports growth underneath a position this screen already owns.
  const seenTopRef = useRef(-1);
  // ...and where its END was then — the largest `scrollTop` the box could hold.
  // Content that LEAVES (a card collapsed, a running-turn bubble replaced by its shorter
  // row) and a viewport that GROWS (the keyboard going back down) both lower that
  // limit, and the browser clamps the reader to it: an upward move nobody made.
  const seenBottomRef = useRef(-1);
  // The end the reader is REACHING FOR. Re-aimed on every scroll event that
  // finds them more than a screen away, and FROZEN once they are inside that
  // last screen: from there on, a running turn's growth is not distance they chose
  // to keep, and measuring it as such is what stopped a streaming session from
  // ever following its own newest turn again. Read by `arrivedAtEnd`.
  const aimedEndRef = useRef(0);
  // ...and the LOWEST that end passed through since that measurement. Both observers
  // below run before paint and see ends `handleScroll`'s batched read never does: a
  // handover drops the bubble and mounts its row in stages, so the transcript DIPS
  // and grows back between two scroll events while the browser clamps the reader on
  // the way through. Credited against the end as it stands by then, that clamp read
  // as a retreat, dropped the follow, and the anchor put the reader back onto the
  // turn ABOVE the one that had just finished (BLO-170).
  const lowestEndRef = useRef(-1);
  const markLowestEnd = useCallback((box: HTMLElement | null) => {
    if (!box) return;
    const end = bottomOf(box);
    if (lowestEndRef.current < 0 || end < lowestEndRef.current) lowestEndRef.current = end;
  }, []);
  // ...and whether ANYTHING under the scroller changed since that measurement. The
  // browser clamps `scrollTop` only while the layout moves, and a commit can shrink
  // the transcript for one forced layout and grow it back in the same task: that dip
  // reaches no observer, only the clamp it left behind does. A transcript at rest
  // cannot move the reader, so whatever moves it then was the reader's doing.
  const layoutChangedRef = useRef(false);

  // A smooth move glides only its last screen (lib/scroll-glide). Returns the function
  // that stops listening for the end of that glide.
  const scrollToEnd = useCallback(
    (behavior: ScrollBehavior = 'auto', onEnd?: () => void): (() => void) => {
      const viewport = scrollRef.current;
      if (!viewport) return () => {};
      followingRef.current = true;
      let stop = () => {};
      if (behavior === 'smooth') stop = glideTo(viewport, () => viewport.scrollHeight, onEnd);
      else viewport.scrollTo({ top: viewport.scrollHeight, behavior });
      correctedTopRef.current = viewport.scrollTop;
      syncJump();
      return stop;
    },
    [syncJump, scrollRef, followingRef],
  );

  // A jump clamped at the end follows layout changes, not the next reader gesture.
  const jumpToEndRef = useRef(false);

  // The end of a running turn moves many times a second. Follow it in one smooth motion.
  const endFollowRef = useRef<EndFollow | null>(null);
  const isFollowMoving = useCallback(() => endFollowRef.current?.isMoving() ?? false, []);
  const followGrowth = useCallback((viewport: HTMLElement) => {
    if (!endFollowRef.current) endFollowRef.current = new EndFollow({
      isAllowed: () =>
        (followingRef.current || jumpToEndRef.current) && !readerOwnsScroll() &&
        !submitScrollActiveRef.current && !outlineGlidingRef.current &&
        !isViewportRotating() && !rotationRestorePendingRef.current,
      onMove: (box) => {
        // Our own step. `handleScroll` must not read it as the reader's.
        correctedTopRef.current = box.scrollTop;
        // The lowest end counts from the same reading, or the reader's next move up counts
        // as the browser's clamp to the end before this growth.
        seenTopRef.current = box.scrollTop;
        seenBottomRef.current = lowestEndRef.current = bottomOf(box);
      },
    });
    const newest = transcriptRef.current?.lastElementChild;
    endFollowRef.current.grow(
      viewport,
      newest instanceof HTMLElement && newest.dataset.live && wantsLiveMotion() ? newest : null,
    );
  }, [
    followingRef, jumpToEndRef, submitScrollActiveRef, outlineGlidingRef, rotationRestorePendingRef,
    transcriptRef,
  ]);
  useEffect(() => () => endFollowRef.current?.stop(), []);

  // Moves the view by the growth above the reader's line, and keeps the reader's own motion.
  // `above` is that growth, for a reader who began to scroll before a line was taken.
  const billGrowth = useCallback((viewport: HTMLElement, above = 0) => {
    const before = viewport.scrollTop;
    if (!applyScrollAnchorGrowth(viewport, scrollAnchorRef.current, ballastRef.current) &&
        followingRef.current && above > 0) shiftScroller(viewport, above);
    const moved = viewport.scrollTop - before;
    if (moved === 0) return;
    correctedTopRef.current = viewport.scrollTop;
    // The last readings move with the view, so `handleScroll` measures only the reader's
    // own move. Else it reads this move as the reader's arrival at the end, and follows again.
    for (const reading of [seenTopRef, seenBottomRef, lowestEndRef, aimedEndRef])
      if (reading.current > 0) reading.current += moved;
  }, [scrollAnchorRef, ballastRef, followingRef]);

  // A trace can grow in a child commit before the resize observer runs. `above` is the
  // height that it put above the steps that stood there.
  const followTraceGrowth = useCallback((above: number) => {
    const viewport = scrollRef.current;
    if (!viewport || submitScrollActiveRef.current || outlineGlidingRef.current ||
        isViewportRotating() || rotationRestorePendingRef.current) return;
    if (followingRef.current && !readerOwnsScroll()) followGrowth(viewport);
    else billGrowth(viewport, above);
  }, [
    followGrowth, billGrowth, scrollRef, submitScrollActiveRef, outlineGlidingRef, rotationRestorePendingRef,
    followingRef,
  ]);

  // A reader who is following when a turn ENDS has to be carried across the whole
  // handover. The content observer is the only thing that re-pins them, and it stands
  // down for the reader's gesture grace — so a nudge of the wheel while the bubble is
  // swapped for its persisted row vetoes exactly the frames that row's pixels land in,
  // and nothing re-measures once the grace expires. Measured on a long session: the
  // swap grew the transcript by 388 px, the pin never moved, and the reader was left
  // looking at the answer of the PREVIOUS turn (BLO-170).
  // So hold the follow for the length of the swap: re-pin every frame no hand is on
  // the scroller, keep watching while one is, and stop once the transcript's own
  // height has held still with no gesture left to wait out.
  const handoverFollowFrameRef = useRef<number | null>(null);
  const followThroughHandover = useCallback(() => {
    if (handoverFollowFrameRef.current !== null || !followingRef.current) return;
    const settled = heightSettler();
    const startedAt = Date.now();
    const step = () => {
      handoverFollowFrameRef.current = null;
      const viewport = scrollRef.current;
      // Only the reader ends this: `handleScroll` clears the follow for a real
      // retreat, and a follow they never dropped outlives the swap.
      if (!viewport || !followingRef.current) return;
      const quiet = settled(viewport.scrollHeight);
      const readerOwns = readerOwnsScroll();
      if (!readerOwns && !submitScrollActiveRef.current && !isViewportRotating()) {
        followEnd(viewport);
        correctedTopRef.current = viewport.scrollTop;
        syncJump();
      }
      // A height that holds still is settled only once nobody is touching it: the
      // pixels that landed under a gesture still have to be billed after it.
      if ((quiet && !readerOwns) || Date.now() - startedAt > HANDOVER_FOLLOW_MAX_MS) return;
      handoverFollowFrameRef.current = window.requestAnimationFrame(step);
    };
    handoverFollowFrameRef.current = window.requestAnimationFrame(step);
  }, [syncJump, followingRef, scrollRef, submitScrollActiveRef]);

  // Sending is a transition into the newly authored turn, not a correction. The old
  // eager pin ran before React mounted that turn, did no useful movement, and the
  // content observer then snapped to the new end. Start one smooth movement from the
  // committed DOM instead; reduced-motion readers still land there immediately.
  useLayoutEffect(() => {
    if (!submitScrollRequest) return;
    const viewport = scrollRef.current;
    if (!viewport) return;
    const reduceMotion =
      typeof window.matchMedia === 'function' &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    if (reduceMotion) {
      submitScrollActiveRef.current = false;
      scrollToEnd('auto');
      return;
    }

    const start = viewport.scrollTop;
    const end = Math.max(0, viewport.scrollHeight - viewport.clientHeight);
    submitScrollActiveRef.current = Math.abs(start - end) >= 1;
    const finish = () => {
      submitScrollActiveRef.current = false;
      if (followingRef.current && !readerOwnsScroll()) {
        followEnd(viewport);
        correctedTopRef.current = viewport.scrollTop;
        syncJump();
      }
    };
    const stop = scrollToEnd('smooth', finish);
    return () => {
      stop();
      submitScrollActiveRef.current = false;
    };
  }, [scrollToEnd, submitScrollRequest, syncJump, scrollRef, submitScrollActiveRef, followingRef]);

  // Without a saved place, follow the newest turn through hydration.
  const pinToEnd = useCallback(() => {
    scrollToEnd('auto');
  }, [scrollToEnd]);

  const releasePin = useCallback(() => {
    jumpToEndRef.current = false;
    outlineLandingRef.current = null;
    // A follower holds no line. Take one as the gesture begins: until `handleScroll` has seen
    // the move, content that mounts above the reader is billed against it.
    if (followingRef.current && !scrollAnchorRef.current && scrollRef.current && transcriptRef.current)
      scrollAnchorRef.current = scrollAnchorFor(scrollRef.current, transcriptRef.current);
  }, [outlineLandingRef, followingRef, scrollAnchorRef, scrollRef, transcriptRef]);

  return {
    syncJump, correctedTopRef, seenTopRef, seenBottomRef, aimedEndRef, lowestEndRef, markLowestEnd,
    layoutChangedRef, scrollToEnd, followGrowth, isFollowMoving,
    followTraceGrowth, billGrowth, handoverFollowFrameRef, followThroughHandover,
    pinToEnd, jumpToEndRef, releasePin,
  };
}

export function useScrollAnchors({
  followState: {
    outlineLandingRef, scrollAnchorRef, scrollRef, outlineGlidingRef, transcriptRef, submitScrollActiveRef,
    rotationRestorePendingRef, flushRunningTurnEventsBeforeRotationRestoreRef, followingRef, ballastRef,
  },
  transcriptFollow: {
    syncJump, correctedTopRef, markLowestEnd, layoutChangedRef, scrollToEnd, followGrowth, billGrowth, jumpToEndRef,
  },
}: Pick<SessionParts, 'followState' | 'transcriptFollow'>) {
  // Rotation reflows the whole transcript: every wrapped line changes width, so
  // the pixel `scrollTop` you were reading at stops pointing at the same turn
  // and the reader lands somewhere else entirely. The browser's own scroll
  // anchoring cannot rescue it — this scroller runs `[overflow-anchor:none]` so
  // that loading earlier turns stays stable — so anchor it ourselves: remember
  // the turn at the top edge before the flip and put it back after, or simply
  // stay pinned to the bottom when that is where the reader was.
  // The frame in which `handleScroll` read the anchor. The observer below asks for the
  // same reading in the same frame, and the transcript is deep: one reading is enough.
  const anchorFrameRef = useRef(-1);
  // The turns above the oldest mounted turn, and the mounted turns: the ballast's measure.
  const earlierTurnsRef = useRef(0);
  const mountedTurnsRef = useRef(0);

  const captureScrollAnchor = useCallback(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    if (!viewport || !transcript) return;
    // Following the running turn needs no anchor: the bottom IS the anchor, but not under a
    // hand. A reader who begins to leave the end stands on a line before the follow drops.
    if (followingRef.current && !readerOwnsScroll()) {
      scrollAnchorRef.current = null;
      return;
    }
    // A scroller sitting exactly where the corrector left it means nothing the
    // reader did moved it: every scroll event since was the echo of a
    // correction, and re-reading the fold there re-anchors onto history that
    // landed above the reader in the same frame — React commits the next chunk
    // from a task, before the frame this would run in, so that push is never
    // billed. Measured, it leaked 14 477 px of a 33 425 px "↑ Load earlier".
    // An anchor whose element was UNMOUNTED still holds the pixel the reader
    // chose, and the corrector above stands on that pixel while the replacement
    // row mounts: re-reading the fold there is how the reader's line was lost at
    // the end of a turn (BLO-170). Connected or not, a scroller sitting where the
    // corrector left it has not been touched by the reader.
    const isEcho = scrollAnchorRef.current && isCorrectionEcho(viewport, correctedTopRef.current);
    // A gesture moves the scroller between two readings, and history that a commit
    // landed above the reader in between is in the next reading already. Bill that
    // growth from the held anchor first, or no corrector ever sees it.
    // Momentum is the reader's motion too, long after the gesture grace.
    if (readerOwnsScroll() || scrollInMotion()) billGrowth(viewport);
    if (!isEcho) scrollAnchorRef.current = scrollAnchorFor(viewport, transcript);
  }, [scrollRef, transcriptRef, scrollAnchorRef, correctedTopRef, followingRef, billGrowth]);

  const restoreScrollAnchor = useCallback(() => {
    const viewport = scrollRef.current;
    if (!viewport) return;
    if (followingRef.current) scrollToEnd('auto');
    else applyScrollAnchor(viewport, scrollAnchorRef.current, ballastRef.current);
  }, [scrollToEnd, scrollRef, scrollAnchorRef, ballastRef, followingRef]);

  // Sizes the ballast for the earlier turns that are left, and removes it after the
  // last one. It writes the scroll position, so it runs only when the transcript rests
  // or when the reader gets to room that no turn will fill.
  const settleBallast = useCallback(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    const ballast = ballastRef.current;
    if (!viewport || !transcript || !ballast) return;
    const held = ballastHeight(ballast);
    const room = ballastRoomFor(transcript, mountedTurnsRef.current, earlierTurnsRef.current);
    const seesContent = held <= 0 || viewport.scrollTop + viewport.clientHeight > held;
    // The estimate changes with each turn that mounts. Do not follow it step by step.
    if (seesContent && (room > 0 ? held >= room / 2 && held <= room * 2 : held === 0)) return;
    resizeBallast(viewport, ballast, room);
    correctedTopRef.current = -1;
    captureScrollAnchor();
    correctedTopRef.current = viewport.scrollTop;
    syncJump();
  }, [captureScrollAnchor, syncJump, scrollRef, transcriptRef, ballastRef, correctedTopRef]);

  // THE one owner of "the reader keeps their line". Rows land above the fold from
  // three directions — history prepends, the backfill that refills the render
  // window, and traces ramping their segments — and each corrector that
  // compensated its own growth billed the same frame again: measured, a
  // 39 730 px "↑ Load earlier" walked the scroller 59 910 px. A content-box
  // observer sees every one of those mutations in the frame it lands, before
  // paint, and re-seating an anchored child is idempotent — whoever ran first
  // fixed the frame and the next entry measures zero.
  useEffect(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    if (!viewport || !transcript || typeof ResizeObserver === 'undefined') return;
    let frame: number | null = null;
    // `captureScrollAnchor` already ignores the echo of our own corrections.
    // Rotation is its own transaction and owns the anchor for its duration.
    const busy = () => isViewportRotating() || rotationRestorePendingRef.current;
    const recapture = (now?: number) => {
      frame = null;
      if (now !== undefined && anchorFrameRef.current === now) return;
      if (!busy()) captureScrollAnchor();
    };
    const handleViewportScroll = () => {
      if (frame === null) frame = window.requestAnimationFrame(recapture);
    };
    const noteLayoutChange = () => {
      layoutChangedRef.current = true;
    };
    const mutations =
      typeof MutationObserver === 'undefined' ? null : new MutationObserver(noteLayoutChange);
    const observer = new ResizeObserver(() => {
      // Before any early return: a dip this callback sees is a clamp the reader's
      // next scroll event must not read as a retreat of their own.
      markLowestEnd(viewport);
      noteLayoutChange();
      if (busy() || outlineGlidingRef.current) return;
      const landing = outlineLandingRef.current;
      if (landing && Date.now() <= landing.expires && !readerMayBeScrolling()) {
        landing.seat();
        return;
      }
      outlineLandingRef.current = null;
      const readerOwns = readerOwnsScroll();
      // The send transition is already carrying this viewport to the end. Any direct
      // correction here would turn that one movement into the reported snap.
      if (submitScrollActiveRef.current && !readerOwns) return;
      // The end is its own anchor, and a hand on the glass owns the scroller: in
      // both cases the reader's line is wherever they just put it, so re-read it.
      // Under a hand, `captureScrollAnchor` first bills growth that landed above it.
      // A flick is the reader's motion too. `captureScrollAnchor` bills the growth
      // without the reader's own move, which a restore of their pixel would undo.
      if (followingRef.current || jumpToEndRef.current || readerOwns || scrollInMotion()) {
        // For a reader following the end, the end IS the anchor. This callback
        // sees every content change before paint, regardless of whether a stream
        // flush adds one line or mounts a whole tool/result card. Only a real
        // reader gesture may surrender that follow.
        if ((followingRef.current || jumpToEndRef.current) && !readerOwns) {
          followGrowth(viewport);
          correctedTopRef.current = viewport.scrollTop;
          syncJump();
        }
        captureScrollAnchor();
        return;
      }
      // Otherwise hold the line the reader chose. `captureScrollAnchor` refuses
      // to re-read the fold while the scroller sits where this left it, so the
      // anchor survives the whole growth window and every pixel that lands
      // above it is billed exactly once: measured, a 33 417 px "↑ Load earlier"
      // moved the scroller 33 416 px and the reader's turn 1 px.
      // The element can also be GONE: a finished turn hands its place to the
      // persisted row, which mounts in stages, so for a frame or two the
      // transcript is SHORTER than either of them and the browser clamps the
      // reader towards an end that came up to meet them. Re-reading the fold
      // there froze that clamp as the line they had chosen, and the turn they
      // were reading ended by moving under them (BLO-170). The pixel they chose
      // outlives the element they chose it by: put them back on it, and re-read
      // the fold only once the transcript is tall enough to honour it again.
      if (!applyScrollAnchor(viewport, scrollAnchorRef.current, ballastRef.current)) {
        const chosenTop = scrollAnchorRef.current?.top;
        if (chosenTop === undefined) captureScrollAnchor();
        else {
          seatScroller(viewport, chosenTop);
          if (Math.abs(viewport.scrollTop - chosenTop) < 1) captureScrollAnchor();
        }
      }
      correctedTopRef.current = viewport.scrollTop;
    });
    observer.observe(transcript);
    mutations?.observe(transcript, { childList: true, characterData: true, subtree: true });
    viewport.addEventListener('scroll', handleViewportScroll, {
      passive: true,
    });
    recapture();
    return () => {
      observer.disconnect();
      mutations?.disconnect();
      viewport.removeEventListener('scroll', handleViewportScroll);
      if (frame !== null) window.cancelAnimationFrame(frame);
    };
  }, [
    captureScrollAnchor, followGrowth, markLowestEnd, syncJump, scrollRef, transcriptRef,
    rotationRestorePendingRef, layoutChangedRef, outlineGlidingRef, outlineLandingRef,
    submitScrollActiveRef, followingRef, jumpToEndRef, correctedTopRef, scrollAnchorRef, ballastRef,
  ]);

  // A window drag or a panel drag lays the prose out one time, when it stops.
  useLayoutEffect(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    if (!viewport || !transcript) return;
    return holdWidthWhileResizing(transcript, viewport);
  }, [scrollRef, transcriptRef]);

  // Rotation is one transaction: snapshot before intermediate reflows, then wait
  // two paint frames after the final viewport measurement before restoring once.
  // `settle` is intentionally ignored; it only says the OS geometry is still in
  // motion and replaying an anchor there makes the transcript jump.
  useEffect(() => {
    let firstFrame: number | null = null;
    let finalFrame: number | null = null;
    const stop = onViewportRotation((phase) => {
      if (phase === 'start') {
        rotationRestorePendingRef.current = true;
        captureScrollAnchor();
        return;
      }
      if (phase !== 'end') return;
      if (firstFrame !== null) window.cancelAnimationFrame(firstFrame);
      if (finalFrame !== null) window.cancelAnimationFrame(finalFrame);
      firstFrame = window.requestAnimationFrame(() => {
        firstFrame = null;
        // Fold any body frames intentionally held during the animation while
        // there is still a full paint left before the one terminal scroll write.
        flushRunningTurnEventsBeforeRotationRestoreRef.current?.();
        finalFrame = window.requestAnimationFrame(() => {
          finalFrame = null;
          restoreScrollAnchor();
          rotationRestorePendingRef.current = false;
          // The transaction that owned the scroller is over, and the geometry it
          // landed on is the first honest one since the turn began.
          syncJump();
        });
      });
    });
    return () => {
      stop();
      if (firstFrame !== null) window.cancelAnimationFrame(firstFrame);
      if (finalFrame !== null) window.cancelAnimationFrame(finalFrame);
      rotationRestorePendingRef.current = false;
    };
  }, [
    captureScrollAnchor, restoreScrollAnchor, syncJump, rotationRestorePendingRef,
    flushRunningTurnEventsBeforeRotationRestoreRef,
  ]);

  // The offer answers a geometric question, so ask it whenever the geometry moves.
  // A scroll event cannot be the only answer: the scroller shrinks under a grown
  // composer, the transcript grows under a running turn, a fold closes above — and a
  // rotation, whose scroll events this screen drops wholesale, can set the reader
  // down exactly ON the end. That is how an iPad turned to landscape came to sit at
  // the newest turn while still being offered a way to it.
  useEffect(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    if (!viewport || typeof ResizeObserver === 'undefined') return;
    let frame: number | null = null;
    const measure = () => {
      frame = null;
      // Rotation owns the scroller until its own terminal restore, which measures.
      if (isViewportRotating() || rotationRestorePendingRef.current) return;
      syncJump();
    };
    const observer = new ResizeObserver(() => {
      if (frame === null) frame = window.requestAnimationFrame(measure);
    });
    observer.observe(viewport);
    if (transcript) observer.observe(transcript);
    return () => {
      observer.disconnect();
      if (frame !== null) window.cancelAnimationFrame(frame);
    };
  }, [syncJump, scrollRef, transcriptRef, rotationRestorePendingRef]);

  return { anchorFrameRef, earlierTurnsRef, mountedTurnsRef, captureScrollAnchor, settleBallast };
}

export function useViewportPin({
  followState: { scrollRef, followingRef, resumePinRef },
  transcriptFollow: { syncJump, correctedTopRef, aimedEndRef, pinToEnd },
}: Pick<SessionParts, 'followState' | 'transcriptFollow'>) {
  // Keep the reader's scroll position when the app returns to the foreground.
  useEffect(() => {
    const RESUME_AT_END_AFTER_MS = 60_000;
    let wakeGeometryFrame: number | null = null;
    const reconcileWakeGeometry = () => {
      wakeGeometryFrame = null;
      const viewport = scrollRef.current;
      if (!viewport) return;
      // WebKit can emit a scroll while its background viewport is collapsed, then
      // restore the exact bottom before foregrounding without emitting the matching
      // scroll. Geometry is authoritative on wake: never leave a stale “Latest”
      // offer pointing at the pixel already under the reader.
      if (isAtBottom(viewport)) {
        followingRef.current = true;
        aimedEndRef.current = viewport.scrollHeight;
        correctedTopRef.current = viewport.scrollTop;
      }
      syncJump();
    };
    const stopWake = onWake(({ awayMs }) => {
      reconcileWakeGeometry();
      // Native resume can precede WebKit's final viewport restoration by one paint.
      // Measure once more after that paint rather than trusting the suspended box.
      if (wakeGeometryFrame !== null) window.cancelAnimationFrame(wakeGeometryFrame);
      wakeGeometryFrame = window.requestAnimationFrame(reconcileWakeGeometry);
      if (followingRef.current && awayMs >= RESUME_AT_END_AFTER_MS) {
        resumePinRef.current = true;
        pinToEnd();
      }
    });
    return () => {
      if (wakeGeometryFrame !== null) window.cancelAnimationFrame(wakeGeometryFrame);
      stopWake();
    };
  }, [pinToEnd, syncJump, scrollRef, followingRef, aimedEndRef, correctedTopRef, resumePinRef]);
}
