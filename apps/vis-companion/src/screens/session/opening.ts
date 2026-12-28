import { startTransition, useCallback, useEffect, useLayoutEffect, useRef } from 'react';
import { earlierStepsPendingInView } from '../../components/chat-content';
import { FIRST_PAINT_TURNS } from '../../lib/gateway';
import { readerOwnsScroll } from '../../lib/reader-gesture';
import { followEnd, heightSettler } from '../../lib/reading-position';
import {
  currentSafeBottom, isKeyboardInputElement, isViewportRotating, shellViewportHeight, watchKeyboardInset,
} from '../../lib/viewport';
import type { SessionParts } from './model';
import {
  HYDRATE_PATIENCE_MS, HYDRATE_TURNS_PER_FRAME, LOADING_VEIL_MAX_MS, OPENING_RAMP_MAX_MS,
} from './reading';

export function useOpeningWindow({
  conversation: { turns },
  turnState: { loading, setLoading, runningTurn, openingTurn },
  transcriptWindow: { visibleTurnCount, hydratedTurnCount, setHydratedTurnCount },
  followState: { jumpPagingRef, scrollRef, submitScrollActiveRef, followingRef },
  readingPlace: { restoring, initialScrollPendingRef, isOpeningAtEnd, setOpeningAtEnd },
  sessionVisit: { changingVisit },
  transcriptFollow: { scrollToEnd, pinToEnd },
}: Pick<SessionParts,
  'conversation' | 'turnState' | 'transcriptWindow' | 'followState' | 'readingPlace' | 'sessionVisit'
  | 'transcriptFollow'
>) {
  // Drop the veil once the transcript underneath it HOLDS STILL. Whoever asks
  // gets the same single watcher: the first caller owns the frame loop, and the
  // reveal effect below cancels it whenever the ramp moves again, so a chunk
  // landing late restarts the quiet count instead of being revealed mid-growth.
  const revealFrameRef = useRef<number | null>(null);
  const cancelReveal = useCallback(() => {
    if (revealFrameRef.current === null) return;
    window.cancelAnimationFrame(revealFrameRef.current);
    revealFrameRef.current = null;
  }, []);
  const revealWhenSettled = useCallback(() => {
    if (revealFrameRef.current !== null) return;
    const settled = heightSettler();
    const step = () => {
      const scroller = scrollRef.current;
      // A long turn in view grows when its earlier steps land: reveal it whole.
      const isQuiet = settled(scroller?.scrollHeight ?? 0);
      if (isQuiet && !(scroller && earlierStepsPendingInView(scroller))) {
        revealFrameRef.current = null;
        setLoading(false);
        return;
      }
      revealFrameRef.current = window.requestAnimationFrame(step);
    };
    revealFrameRef.current = window.requestAnimationFrame(step);
  }, [scrollRef, setLoading]);

  // Use the outline paging path to bring a saved turn into the mounted window.
  const openingReady = !!(turns.length || (restoring && restoring.id === runningTurn?.id)) &&
    hydratedTurnCount >= Math.min(FIRST_PAINT_TURNS, turns.length);
  if (!changingVisit && openingReady && restoring && loading) setLoading(false);
  useLayoutEffect(() => {
    if (initialScrollPendingRef.current && openingReady) {
      initialScrollPendingRef.current = false;
      if (restoring) {
        followingRef.current = false;
        jumpPagingRef.current = { id: restoring.id, index: restoring.index, attempted: false };
        return;
      }
      pinToEnd();
      // A long turn in view reads its earlier steps next and grows. Hold the sheet
      // over that read, also for a cached session that opens without the sheet.
      const scroller = scrollRef.current;
      if (scroller && earlierStepsPendingInView(scroller)) setLoading(true);
      // Reveal one frame after the opening window is placed — but only when it
      // is already WHOLE. A session whose ramp is still running is revealed by
      // the effect below, once it stops repainting itself (OPENING_RAMP_MAX_MS).
      if (hydratedTurnCount >= Math.min(visibleTurnCount, turns.length)) revealWhenSettled();
      return;
    }
    // Not while the reader is dragging. `followingRef` is a measurement from the
    // last frame, and this effect runs once per backfilled chunk — i.e. every
    // frame — so catching up here would undo the drag AND re-assert following on
    // the way out, teaching the next chunk to do it again. Stand down and let
    // `handleScroll` say where the gesture actually left them.
    if (followingRef.current && !submitScrollActiveRef.current && !readerOwnsScroll())
      scrollToEnd('auto');
  }, [
    turns, restoring, openingReady, visibleTurnCount, hydratedTurnCount, runningTurn?.id,
    openingTurn, scrollToEnd, pinToEnd, revealWhenSettled, initialScrollPendingRef, followingRef,
    jumpPagingRef, scrollRef, setLoading, submitScrollActiveRef,
  ]);

  // Fill the render window back up to the turns ACTUALLY in hand, a chunk per
  // frame. Waiting on the network is not hydration: advancing to the requested
  // window while `turns` was empty made the first honest progress reading jump
  // straight to "5 of 5" even though none of those rows had been prepared yet.
  // Rows land ABOVE the viewport, so a reader at the bottom sees nothing; a reader
  // who scrolled up is held by the scroller's one anchor observer.
  useEffect(() => {
    const target = Math.min(visibleTurnCount, turns.length);
    if (hydratedTurnCount >= target) return;
    // A queued transition can run after a jump has mounted a larger window.
    const advance = (count: number) => count >= target ? count : Math.min(target, count + HYDRATE_TURNS_PER_FRAME);
    let frame: number | null = window.requestAnimationFrame(() => {
      frame = null;
      startTransition(() => setHydratedTurnCount(advance));
    });
    const overdue = window.setTimeout(() => setHydratedTurnCount(advance), HYDRATE_PATIENCE_MS);
    return () => {
      if (frame !== null) window.cancelAnimationFrame(frame);
      window.clearTimeout(overdue);
    };
  }, [hydratedTurnCount, visibleTurnCount, turns.length, setHydratedTurnCount]);

  useEffect(() => {
    if (isOpeningAtEnd && openingReady && hydratedTurnCount >= Math.min(visibleTurnCount, turns.length))
      setOpeningAtEnd(false);
  }, [isOpeningAtEnd, openingReady, hydratedTurnCount, visibleTurnCount, turns.length, setOpeningAtEnd]);

  // The opening ramp repaints the transcript on every frame it hydrates; the
  // reader should meet it settled, not mid-whip. The mounted turn COUNT is not
  // that moment — the pixels of the last chunk keep landing after it (see
  // `heightSettler`) — so hand the reveal to the scroller's own height and cap
  // the wait at OPENING_RAMP_MAX_MS.
  useEffect(() => {
    if (!loading || initialScrollPendingRef.current) return;
    if (hydratedTurnCount >= Math.min(visibleTurnCount, turns.length)) revealWhenSettled();
    const timer = window.setTimeout(() => setLoading(false), OPENING_RAMP_MAX_MS);
    return () => {
      cancelReveal();
      window.clearTimeout(timer);
    };
  }, [
    loading, hydratedTurnCount, visibleTurnCount, turns.length, revealWhenSettled, cancelReveal,
    initialScrollPendingRef, setLoading,
  ]);

  // The loading sheet can never outlive the watchdog (see LOADING_VEIL_MAX_MS).
  useEffect(() => {
    if (!loading) return;
    const timer = window.setTimeout(() => setLoading(false), LOADING_VEIL_MAX_MS);
    return () => window.clearTimeout(timer);
  }, [loading, setLoading]);

  return { openingReady };
}

export function useViewportChanges({
  route: { sid },
  draft: { composerRef },
  followState: {
    scrollRef, submitScrollActiveRef, disclosureScrollFrameRef, scrollMetricsFrameRef,
    rotationRestorePendingRef, viewportHeightRef, shellHeightRef, followingRef,
  },
  readingPlace: { initialScrollPendingRef },
  transcriptFollow: { lowestEndRef, markLowestEnd, handoverFollowFrameRef },
}: Pick<SessionParts, 'route' | 'draft' | 'followState' | 'readingPlace' | 'transcriptFollow'>) {
  // The SCROLLER itself must be observed, independently of the transcript content
  // observer above. Focusing the composer raises the keyboard, which shrinks the
  // shell and therefore the scroller's `clientHeight` while the transcript's own
  // height never changes — so a content-only observer stays silent, `scrollTop` is
  // left where it was, and the bottom of the conversation slides under the keyboard.
  // That is the "I tapped the input and got scrolled up" jump: nothing scrolled, the
  // window shrank around a reader who was pinned to the end.
  useEffect(() => {
    const viewport = scrollRef.current;
    if (!viewport || typeof ResizeObserver === 'undefined') return;
    viewportHeightRef.current = viewport.clientHeight;
    shellHeightRef.current = shellViewportHeight();
    // Another session's transcript, another end: a dip recorded against the one that
    // just left must not forgive a clamp in this one.
    lowestEndRef.current = -1;

    // Only the composer's keyboard re-pins the end. A field elsewhere keeps the lines.
    const keyboardBelongsElsewhere = () => {
      const active = document.activeElement;
      return isKeyboardInputElement(active) && active !== composerRef.current;
    };
    // A field over the session (a sheet) lets the scroller reach under its keyboard.
    // The box then keeps its height, so no follow moves the lines and no clamp
    // moves them back when the keyboard falls. A live turn grew the transcript
    // under a one-time code sheet, and its close moved the lines by the keyboard.
    // The composer trades its safe bottom for the room it keeps over a keyboard, so the
    // reach is shorter by the difference. Only a keyboard that rises for such a field reaches.
    let fieldOverSession = false;
    let lastInset = 0;
    const reachUnder = (inset: number) => {
      const reaches = inset > 0 && (lastInset === 0 ? fieldOverSession : viewport.hasAttribute('data-under-keyboard'));
      lastInset = inset;
      viewport.toggleAttribute('data-under-keyboard', reaches);
      viewport.style.marginBottom = reaches ? `calc(env(safe-area-inset-bottom) - ${currentSafeBottom()} - ${inset}px)` : '';
    };
    const stopReaching = watchKeyboardInset(reachUnder);
    const noteKeyboardOwner = (event: FocusEvent) => {
      const field = event.target;
      if (!(field instanceof Element) || !isKeyboardInputElement(field)) return;
      fieldOverSession = field !== composerRef.current && !viewport.contains(field);
      // The composer's keyboard takes the scroller's bottom at once.
      if (!fieldOverSession && viewport.hasAttribute('data-under-keyboard')) {
        viewport.removeAttribute('data-under-keyboard');
        viewport.style.marginBottom = '';
      }
    };
    document.addEventListener('focusin', noteKeyboardOwner);
    const observer = new ResizeObserver(() => {
      // The keyboard going down GROWS this box and lowers its end under the reader:
      // the same clamp the content observer records, from the viewport's side.
      markLowestEnd(viewport);
      // Composer-only height changes consume the scroller bottom and need no correction.
      // Shell/keyboard resizing and rotation retain their separate snapshot handling.
      if (isViewportRotating() || rotationRestorePendingRef.current) {
        const box = scrollRef.current;
        if (box) viewportHeightRef.current = box.clientHeight;
        shellHeightRef.current = shellViewportHeight();
        return;
      }
      const box = scrollRef.current;
      let composerOnly = false;
      if (box) {
        const previous = viewportHeightRef.current;
        const height = box.clientHeight;
        viewportHeightRef.current = height;
        const shell = shellViewportHeight();
        const shellMoved =
          shellHeightRef.current === null || Math.abs(shell - shellHeightRef.current) > 1;
        shellHeightRef.current = shell;
        // A field over the session (a one-time code sheet) owns the keyboard. Reported
        // on an iPhone: the transcript above the sheet scrolled by the keyboard, and
        // then by the safe bottom that the composer gave up. Every change here comes
        // off the bottom edge, so lines that stay put are correct.
        if (previous !== null && previous !== height && keyboardBelongsElsewhere()) return;
        if (previous !== null && previous !== height) {
          // ...unless the reader is parked at the END. Those pixels come off the
          // scroller's bottom edge, so the last streamed line slides under the
          // grown composer and simply stays there: following is silently broken
          // until the next chunk snaps the view back by the whole accumulated
          // gap. Re-pin in the frame it grew — one line, not a leap.
          // The footer grew (queue, draft): a reader at the end stays at the end.
          if (!shellMoved) {
            const wasAtEnd = box.scrollHeight - box.scrollTop - previous <= 64;
            if (!followingRef.current && wasAtEnd && previous > height && !readerOwnsScroll()) {
              followingRef.current = true;
              followEnd(box);
            }
            composerOnly = !followingRef.current;
          }
          else if (followingRef.current && !submitScrollActiveRef.current && !readerOwnsScroll()) {
            // Pin in THIS callback, not in the frame after it. A
            // `ResizeObserver` still runs before the browser paints, so writing
            // the end here lands in the very frame the keyboard shrank the
            // shell. Deferring it to the next animation frame paints one frame
            // of the OLD `scrollTop` against the NEW
            // height — the newest turn sitting a keyboard's height above the
            // bottom — and then snaps it down: the small jump a reader sees
            // every time the composer is tapped (measured on iOS: 274 px).
            followEnd(box);
          }
          // A reader parked in HISTORY gets nothing, for the same reason the
          // composer case gets nothing: the keyboard takes its pixels off the
          // scroller's bottom edge, so every line already on screen keeps its
          // exact y and their page is still correct. Moving them by the shell's
          // whole delta is what a tap reads as "the transcript shot off" — and
          // a tap anywhere outside the composer is exactly what takes the
          // keyboard DOWN, so a stray tap in the middle of the screen threw the
          // reader 274 px (of a 568 px screen, measured on an iPhone 17 Pro)
          // through a transcript they were reading.
        }
      }
      if (
        composerOnly ||
        !followingRef.current ||
        submitScrollActiveRef.current ||
        readerOwnsScroll()
      )
        return;
      // The opening correction owns the scroller until it places the first useful
      // paint, so a viewport correction must not race it.
      if (initialScrollPendingRef.current || !box) return;
      // Keep a followed viewport pinned when its own box changes size. Transcript
      // growth belongs exclusively to the content observer above; letting this
      // observer watch both boxes gave one mutation two competing scroll writers.
      followEnd(box);
    });
    observer.observe(viewport);

    return () => {
      observer.disconnect();
      document.removeEventListener('focusin', noteKeyboardOwner);
      stopReaching();
      viewport.removeAttribute('data-under-keyboard');
      viewport.style.marginBottom = '';
      if (disclosureScrollFrameRef.current !== null) {
        window.cancelAnimationFrame(disclosureScrollFrameRef.current);
        disclosureScrollFrameRef.current = null;
      }
      if (scrollMetricsFrameRef.current !== null) {
        window.cancelAnimationFrame(scrollMetricsFrameRef.current);
        scrollMetricsFrameRef.current = null;
      }
      if (handoverFollowFrameRef.current !== null) {
        window.cancelAnimationFrame(handoverFollowFrameRef.current);
        handoverFollowFrameRef.current = null;
      }
    };
  }, [
    markLowestEnd, sid, scrollRef, viewportHeightRef, shellHeightRef, lowestEndRef, composerRef,
    rotationRestorePendingRef, followingRef, submitScrollActiveRef, initialScrollPendingRef,
    disclosureScrollFrameRef, scrollMetricsFrameRef, handoverFollowFrameRef,
  ]);
}
