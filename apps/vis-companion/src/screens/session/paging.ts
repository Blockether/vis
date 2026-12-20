import { useEffect, useRef } from 'react';
import { untilScrollRests } from '../../lib/reader-gesture';
import { ballastHeight } from '../../lib/viewport';
import type { SessionParts } from './model';
import {
  INITIAL_VISIBLE_TURNS, LOAD_EARLIER_MARGIN, LOAD_EARLIER_REACH_BELOW, ballastRoomFor,
} from './reading';

export function useEarlierTurns({
  route: { client, sid },
  conversation: { setTurns, turns },
  sessionNotices: { setError },
  turnState: { loading },
  transcriptWindow: { setVisibleTurnCount },
  historyOffset: { earlierRemaining, setEarlierRemaining },
  historyRequest: { loadingEarlier, setLoadingEarlier, earlierFailed, setEarlierFailed, earlierSidRef },
  followState: { scrollRef, transcriptRef, followingRef, ballastRef, checkEarlierRef },
  readingPlace: { restoring },
  scrollAnchors: { earlierTurnsRef, mountedTurnsRef, settleBallast },
  transcriptHistory: { proveHistory, recoverTraces },
  sessionEvents: { transcriptProofSignal },
  visibleTurns: { windowedTurns, visibleStart, renderStart, earlierTotal },
}: Pick<SessionParts,
  'route' | 'conversation' | 'sessionNotices' | 'turnState' | 'transcriptWindow' | 'historyOffset' |
  'historyRequest' | 'followState' | 'readingPlace' | 'scrollAnchors' | 'transcriptHistory' |
  'sessionEvents' | 'visibleTurns'
>) {
  // Rows are about to land ABOVE the viewport. Stopping the follow is all this
  // has to do: the anchor observer holds the reader's line for every mutation.
  const anchorPrepend = () => {
    followingRef.current = false;
  };
  // The scroll mark loads a window shorter than the screen with the reader at its
  // end. That reader still follows: a running turn keeps its latest line in view.
  const prependEarlier = () => {
    const scroller = scrollRef.current;
    if (scroller && scroller.scrollHeight - scroller.scrollTop - scroller.clientHeight <= 1) return;
    anchorPrepend();
  };

  // Do not fetch hidden traces. Each visible trace reads its own missing steps.
  const revealingEarlierRef = useRef('');

  // "Earlier" has two sources: rows already fetched but hidden by the render
  // window, and history still on the gateway. Reveal local rows first, and read
  // the next gateway page while some of them are still left, so a reader
  // scrolling up does not wait at the top for the network.
  const loadEarlierTurns = () => {
    if (visibleStart <= 0) {
      // The window can be wider than the turns in hand: a session can open with fewer
      // turns than the window takes. Close it to them, or the page would mount into
      // the spare room at once, above a reader who is in motion.
      setVisibleTurnCount((count) => Math.min(count, windowedTurns));
      readEarlierPage();
      return;
    }
    if (revealingEarlierRef.current === sid) return;
    if (visibleStart <= 2 * INITIAL_VISIBLE_TURNS) readEarlierPage();
    const asked = sid;
    revealingEarlierRef.current = asked;
    // The turns land above the reader. The ballast takes their height, so they can
    // mount in a flick. Without that room they wait until the transcript stops moving.
    // Measured on an iOS simulator: turns that mounted in a flick with a scroll write
    // showed the transcript some hundred pixels away from its line for one frame, at
    // each step of the ramp.
    void (ballastHoldsReveal() ? Promise.resolve() : untilScrollRests())
      .then(() => {
        if (revealingEarlierRef.current === asked) revealingEarlierRef.current = '';
        if (earlierSidRef.current !== asked) return;
        prependEarlier();
        setVisibleTurnCount((count) => Math.min(turns.length, count + INITIAL_VISIBLE_TURNS));
      });
  };
  // True when the ballast has room for the turns that one reveal mounts.
  const ballastHoldsReveal = () => {
    const transcript = transcriptRef.current;
    const held = ballastHeight(ballastRef.current);
    if (!transcript || held <= 0) return false;
    const turns = Math.min(earlierTurnsRef.current, INITIAL_VISIBLE_TURNS);
    return held >= ballastRoomFor(transcript, mountedTurnsRef.current, turns);
  };
  // A page only joins the held rows: the window counts from the newest turn, so
  // nothing on screen moves. The mark then reveals them as it reveals each held row.
  const readEarlierPage = () => {
    if (loadingEarlier || earlierFailed || earlierRemaining <= 0) return;
    setLoadingEarlier(true);
    const asked = sid;
    const signal = transcriptProofSignal.current;
    void client
      .transcriptEarlier(sid, signal, undefined, true)
      .then((older) => {
        if (earlierSidRef.current !== asked) return;
        // No page means the window already starts at the first turn.
        if (older && !signal?.aborted) {
          proveHistory(older);
          setTurns(older);
          if (signal) void recoverTraces(older, signal);
        }
        setEarlierRemaining(client.transcriptWindow(sid).offset);
      })
      .catch((cause: unknown) => {
        if (signal?.aborted || earlierSidRef.current !== asked) return;
        // A failed page waits for the reader's retry, not for the next scroll past it.
        setEarlierFailed(true);
        setError((cause as Error).message);
      })
      .finally(() => setLoadingEarlier(false));
  };
  const earlierMarkRef = useRef<HTMLDivElement>(null);
  const loadEarlierRef = useRef(loadEarlierTurns);
  useEffect(() => {
    loadEarlierRef.current = loadEarlierTurns;
  });
  const earlierArmed =
    !restoring &&
    !loading &&
    !earlierFailed &&
    renderStart === visibleStart &&
    (visibleStart > 0 || (earlierRemaining > 0 && !loadingEarlier));
  useEffect(() => {
    const mark = earlierMarkRef.current;
    const scroller = scrollRef.current;
    if (!earlierArmed || !mark || !scroller) return;
    // The observer and the scroll frame can both see the same edge. Claim it once.
    const load = () => {
      if (checkEarlierRef.current !== check) return;
      checkEarlierRef.current = null;
      observer?.disconnect();
      loadEarlierRef.current();
    };
    // A flick can pass the mark into the ballast without an intersection report.
    // Check again when a page lands, even if the reader has stopped scrolling.
    const check = () => {
      const height = scroller.clientHeight;
      if (height > 0 && scroller.scrollTop <= ballastHeight(ballastRef.current) + height) load();
    };
    const observer = typeof IntersectionObserver === 'undefined' ? null : new IntersectionObserver(
      (entries) => {
        if (entries.some((entry) => entry.isIntersecting)) load();
      },
      { root: scroller, rootMargin: `${LOAD_EARLIER_MARGIN} 0px ${LOAD_EARLIER_REACH_BELOW} 0px` },
    );
    checkEarlierRef.current = check;
    observer?.observe(mark);
    check();
    return () => {
      checkEarlierRef.current = null;
      observer?.disconnect();
    };
  }, [earlierArmed, visibleStart, earlierRemaining, scrollRef, checkEarlierRef, ballastRef]);

  // THE BALLAST KEEPS ITS SIZE IN A FLICK AND GETS A NEW ONE AT REST. A change of its
  // size writes the scroll position, see `settleBallast`. The one exception is room
  // left after the last earlier turn: a reader who gets to it is at the first turn.
  useEffect(() => {
    const viewport = scrollRef.current;
    if (loading || !viewport) return;
    const stop = new AbortController();
    let waiting = false;
    const settleAtRest = () => {
      if (waiting) return;
      waiting = true;
      void untilScrollRests(stop.signal).then(() => {
        waiting = false;
        if (!stop.signal.aborted) settleBallast();
      });
    };
    const handleBallastScroll = () => {
      if (earlierTurnsRef.current <= 0 && viewport.scrollTop < ballastHeight(ballastRef.current))
        settleBallast();
      else settleAtRest();
    };
    viewport.addEventListener('scroll', handleBallastScroll, { passive: true });
    settleAtRest();
    return () => {
      stop.abort();
      viewport.removeEventListener('scroll', handleBallastScroll);
    };
  }, [loading, earlierTotal, settleBallast, scrollRef, earlierTurnsRef, ballastRef]);

  return { anchorPrepend, earlierMarkRef };
}
