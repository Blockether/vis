import type { MouseEvent as ReactMouseEvent } from 'react';
import { disclosureAnchor, isDisclosureMoving } from '../../lib/clamp-motion';
import { writeParked } from '../../lib/parked';
import { readerMayBeScrolling, readerOwnsScroll } from '../../lib/reader-gesture';
import {
  arrivedAtEnd, bottomOf, endCameUpToReader, followEnd, isAtBottom, isCorrectionEcho, readerRetreatedFrom,
} from '../../lib/reading-position';
import { savePlace } from '../../lib/transcript-place';
import { isViewportRotating } from '../../lib/viewport';
import type { SessionParts } from './model';

/** The share of the transcript's height that Page Up or Page Down moves, as Chromium pages it. */
export const PAGE_KEY_STEP = 0.9;

export function buildTranscriptGestures({
  followState: {
    scrollAnchorRef, scrollRef, outlineGlidingRef, transcriptRef, submitScrollActiveRef,
    disclosureScrollFrameRef, scrollMetricsFrameRef, rotationRestorePendingRef, followingRef,
    checkEarlierRef,
  },
  readingPlace: { placeKey, restoring },
  transcriptFollow: {
    syncJump, correctedTopRef, seenTopRef, seenBottomRef, aimedEndRef, lowestEndRef, layoutChangedRef,
    pinToEnd,
  },
  scrollAnchors: { anchorFrameRef, captureScrollAnchor },
}: Pick<SessionParts, 'followState' | 'readingPlace' | 'transcriptFollow' | 'scrollAnchors'>) {
  function handleDisclosureClick(event: ReactMouseEvent<HTMLDivElement>) {
    const target = event.target;
    const viewport = scrollRef.current;
    if (!(target instanceof Element) || !viewport) return;

    const disclosure = target.closest('summary, [data-disclosure-toggle]');
    if (!disclosure || !viewport.contains(disclosure)) return;

    // A body under its toggle opens downward; see `disclosureAnchor`.
    const anchor = disclosureAnchor(viewport, disclosure);
    const anchorTop = anchor.getBoundingClientRect().top;
    followingRef.current = false;
    // The line that the transcript observer holds can be in the body that leaves now. The
    // observer then held the text under the body, and scrolled by the height of the body.
    // So it holds no line until this click has put its anchor back.
    scrollAnchorRef.current = null;
    if (disclosureScrollFrameRef.current !== null) {
      window.cancelAnimationFrame(disclosureScrollFrameRef.current);
    }

    const preserveAnchor = () => {
      const activeViewport = scrollRef.current;
      if (!activeViewport || !anchor.isConnected) return;
      const shift = anchor.getBoundingClientRect().top - anchorTop;
      if (Math.abs(shift) <= 0.5) return;
      const top = activeViewport.scrollTop;
      activeViewport.scrollTop += shift;
      // A stuck heading stays while the text moves under it. No scroll can put it back.
      if (Math.abs(anchor.getBoundingClientRect().top - anchorTop - shift) < 0.5) activeViewport.scrollTop = top;
    };
    const holdNewLine = () => {
      const activeViewport = scrollRef.current;
      if (!activeViewport) return;
      scrollAnchorRef.current = null;
      correctedTopRef.current = -1;
      captureScrollAnchor();
      correctedTopRef.current = activeViewport.scrollTop;
    };

    // Keep the anchor for two frames, and for every frame of a body still in motion.
    const settle = (frames: number) => {
      disclosureScrollFrameRef.current = window.requestAnimationFrame(() => {
        disclosureScrollFrameRef.current = null;
        preserveAnchor();
        holdNewLine();
        if (frames > 1 || (disclosure.isConnected && isDisclosureMoving(disclosure))) {
          settle(frames - 1);
          return;
        }
        const activeViewport = scrollRef.current;
        if (!activeViewport) return;
        // The usual 64px slack would scroll a short reply away from its toggle.
        followingRef.current = isAtBottom(activeViewport, 1);
        syncJump();
      });
    };
    settle(2);
  }

  // Measure before the keyboard takes space from the transcript.
  // A reader in history keeps their position.
  function pinBeforeComposerGrowth() {
    const viewport = scrollRef.current;
    if (!viewport) return;
    if (!followingRef.current && !isAtBottom(viewport)) return;
    pinToEnd();
  }

  function handleScroll() {
    // Scroll fires faster than the screen can paint. Batch its geometry reads and
    // anchor scan into one frame to avoid forcing repeated transcript layouts.
    if (scrollMetricsFrameRef.current !== null) return;
    scrollMetricsFrameRef.current = window.requestAnimationFrame((now) => {
      scrollMetricsFrameRef.current = null;
      anchorFrameRef.current = -1;
      const viewport = scrollRef.current;
      if (!viewport) return;
      // Rotation owns the scroll position through its terminal anchor restore.
      // A stale scroll event from a reflow must not change following or overwrite
      // the snapshot while that transaction is pending.
      if (isViewportRotating() || rotationRestorePendingRef.current) return;
      checkEarlierRef.current?.();
      // The one opening correction has already happened; subsequent scroll events
      // belong to the reader and are measured normally — but only the ones that
      // MOVED the scroller. A scroll event that finds it on the same pixel as the
      // last one reports the transcript growing underneath a position this screen
      // already owns, and while a session opens history lands every frame: the
      // measurement then answers "not at the bottom" about a scroller our own pin
      // put at the end, drops `followingRef` and vetoes every later catch-up.
      // Measured on a 46 373 px transcript, the session opened 6 917 px above its
      // newest turn with "↓ Latest" painted over the composer.
      const previousTop = seenTopRef.current;
      const previousBottom = seenBottomRef.current;
      // ...and the lowest end since, including the dips only the observers caught.
      // Consumed and re-armed on every measurement, echo or not: the baseline below
      // moves with it.
      const lowestEnd = lowestEndRef.current < 0 ? bottomOf(viewport) : lowestEndRef.current;
      lowestEndRef.current = bottomOf(viewport);
      const layoutChanged = layoutChangedRef.current || bottomOf(viewport) !== previousBottom;
      layoutChangedRef.current = false;
      const settled = isCorrectionEcho(viewport, previousTop);
      seenTopRef.current = viewport.scrollTop;
      seenBottomRef.current = bottomOf(viewport);
      // A fold can correct the scroll position while still close to the end.
      // Let its last frame decide whether to resume following.
      if (settled || disclosureScrollFrameRef.current !== null) return;
      // A move UP that no reader input can account for, made while the layout under
      // it changed, is the browser clamping the scroller to an end that dipped — often
      // for one forced layout inside a commit, which no observer above ever sees. Read
      // as a retreat, it dropped the follow as a running session opened, leaving its
      // live row under the fold and every later flush unfollowed, and again when a
      // finished turn handed over to its persisted row. Nobody moved: the follow
      // stands, and a reader following the end is put back on it.
      if (viewport.scrollTop < previousTop && layoutChanged && !readerMayBeScrolling()) {
        if (followingRef.current && !submitScrollActiveRef.current && followEnd(viewport)) {
          correctedTopRef.current = viewport.scrollTop;
          seenTopRef.current = viewport.scrollTop;
          seenBottomRef.current = bottomOf(viewport);
        }
        syncJump();
        captureScrollAnchor();
        anchorFrameRef.current = now;
        return;
      }
      // The bottom tolerance only helps a downward gesture ARRIVE at a live end.
      // An upward gesture means “hold this line”, even when it moved less than
      // that tolerance; leaving follow armed there lets the next stream flush
      // snap the scroller straight back after gesture ownership expires.
      const readerOwns = readerOwnsScroll();
      // Native WebKit momentum can outlive touchcancel and the gesture grace. A real
      // upward move still proves retreat; the end-aware reading excludes a clamp.
      const readerRetreated = readerRetreatedFrom(
        viewport,
        previousTop,
        previousBottom,
        lowestEnd,
      );
      // The same clamp read from the other side. Content that LEAVES can only
      // carry the reader TOWARDS the end, and arriving there is something a
      // reader DOES: a position handed to them by a transcript shrinking under
      // their eyes is not an arrival. Counting it as one re-armed the follow on
      // someone reading the middle of the turn that had just finished, and the
      // next catch-up took them to its last line — BLO-170, once per turn.
      const endCameUp = endCameUpToReader(viewport, previousTop, previousBottom, lowestEnd);
      // Being at the end IS following; leaving it is only ever the reader's own
      // doing. `reader-gesture.ts` is the one place that knows the difference,
      // and a scroll event raised by growth, by a clamp or by one of this
      // screen's own catch-ups carries no intent: measuring it cleared the
      // follow on a scroller our own pin had put at the end, and from then on
      // every later catch-up was vetoed.
      // The end that counts is the one they were reaching for; see the ref.
      if (
        viewport.scrollHeight - viewport.scrollTop - viewport.clientHeight >
        viewport.clientHeight
      )
        aimedEndRef.current = viewport.scrollHeight;
      if (readerRetreated) followingRef.current = false;
      // An arrival the reader did not make decides NOTHING: a clamp carries no
      // intent either way, so a follow that was already on survives it and one
      // that was off is not switched on under someone reading further up.
      else if (arrivedAtEnd(viewport, aimedEndRef.current)) {
        if (!endCameUp) followingRef.current = true;
      } else if (readerOwns) followingRef.current = false;
      if (!restoring && followingRef.current && isAtBottom(viewport)) writeParked(placeKey, null);
      syncJump();
      // Keep the rotation anchor fresh: iOS can deliver the orientation signal
      // AFTER the reflow, and by then the top-most turn is already unreadable.
      // Scrolls during a rotation are the reflow's own, never the reader's.
      if (!isViewportRotating()) {
        captureScrollAnchor();
        if (!restoring && !followingRef.current && !outlineGlidingRef.current &&
            !isCorrectionEcho(viewport, correctedTopRef.current)) {
          savePlace(placeKey, viewport, transcriptRef.current, scrollAnchorRef.current?.el);
        }
        anchorFrameRef.current = now;
      }
    });
  }

  return { handleDisclosureClick, pinBeforeComposerGrowth, handleScroll };
}
