import { useCallback, useRef, useState } from 'react';
import { FIRST_PAINT_TURNS } from '../../lib/gateway';
import { readPlace, type TranscriptPlace } from '../../lib/transcript-place';
import type { ScrollAnchor } from '../../lib/viewport';
import type { SessionParts } from './model';

export const INITIAL_VISIBLE_TURNS = 8;

// Assistant turns can contain thousands of syntax-highlighted nodes. Twenty-four
// such turns is still enough DOM to make keyboard resize and momentum scrolling
// hitch on a phone, even when React does not re-render them. Keep the mounted
// window deliberately small; scrolling up to the oldest turn loads older ones.
// Do not spend the next frame after opening a session mounting a second screenful
// of markdown. A small ramp leaves input focus, keyboard animation, and scrolling
// a chance to paint between batches.
export const HYDRATE_TURNS_PER_FRAME = 2;

// A history turn can cost many frames of render work. As a transition, React renders it
// in slices between frames, so a scroll does not stop on it. An urgent update starts that
// render again. When a busy stream holds the turns back this long, they mount as urgent work.
export const HYDRATE_PATIENCE_MS = 1000;

// How long the opening veil may wait for that ramp to FINISH. Every chunk it
// hydrates grows the transcript by thousands of pixels and the corrector's
// re-pin is a frame behind the growth, so a transcript revealed after its first
// two turns paints a different slice of the conversation on each of the ramp's
// frames — measured on a 48 000 px session, 12 frames over ~340ms — which is
// the flicker a reader sees when a session opens. Hold the veil across the ramp
// instead, and cap the wait so a device dropping frames still gets its
// transcript well before the last-resort watchdog below.
export const OPENING_RAMP_MAX_MS = 800;

// How far above the screen the oldest bubble starts the next earlier load. The margin
// is the distance of one flick: the turns mount before the reader gets to them.
export const LOAD_EARLIER_MARGIN = '600%';

// A reader above the oldest bubble sees only the ballast. The load continues for them.
export const LOAD_EARLIER_REACH_BELOW = '1000000px';

// The ballast expects each earlier turn at the mean height of the mounted turns, and
// holds this much more. Turn heights differ by two orders of magnitude.
const BALLAST_SPARE = 1.5;

const BALLAST_MAX = 500_000;

/** The room that `earlier` turns are expected to take above the mounted turns. */
export function ballastRoomFor(transcript: HTMLElement, mounted: number, earlier: number): number {
  if (earlier <= 0) return 0;
  const mean = transcript.offsetHeight / Math.max(1, mounted);
  return Math.min(BALLAST_MAX, Math.ceil(earlier * mean * BALLAST_SPARE));
}

// Last-resort reveal for the loading veil. The veil is dropped by whoever
// finishes first — the transcript read, or the scroll effect one animation
// frame after the first paint — and BOTH can be lost on mobile: a webview that
// is frozen at that moment runs no animation frame, and a request suspended
// with the app can settle never. The pending flag is consumed either way, so
// nothing re-arms the reveal and the session looks permanently stuck. Reveal
// after this: a transcript that is still loading paints when it lands. Without
// turns the pane keeps the sheet until it knows them or has an error to show.
export const LOADING_VEIL_MAX_MS = 12_000;

export function useTranscriptWindow() {
  const [showJump, setShowJump] = useState(false);
  const [remainingMessages, setRemainingMessages] = useState(0);
  // The transcript row that TOOK OVER from the running-turn bubble this visit. It mounts
  // holding pixels the reader is already looking at, so it mounts WHOLE — see
  // `IterationTrace`'s `whole` in `ChatContent`.
  const [handedOverRowId, setHandedOverRowId] = useState('');
  const [visibleTurnCount, setVisibleTurnCount] = useState(INITIAL_VISIBLE_TURNS);
  // How much of that window is actually mounted right now. Ramps to
  // `visibleTurnCount` off the critical path; never shrinks the window itself,
  // so the history boundary stays stable while it fills.
  const [hydratedTurnCount, setHydratedTurnCount] = useState(FIRST_PAINT_TURNS);
  // BLO-170: the window counts back from the NEWEST turn, so admitting the finished
  // turn's durable row pushes the oldest mounted row out of it in the very commit
  // the new row arrives. The transcript loses that row's height for one frame, the
  // scroller clamps the reader into the shorter page, and the anchor cannot put
  // them back while the content is too short to hold their position — the jump at
  // the end of a turn. A row on screen stays on screen: widen the window by the row
  // that landed, in the SAME batch as the swap, so the short frame never exists.
  // The window keeps it for the rest of the visit, the way "load earlier" keeps
  // what it revealed; reopening the session starts from `INITIAL_VISIBLE_TURNS`.
  const widenWindowForHandover = useCallback(() => {
    setVisibleTurnCount((count) => count + 1);
    setHydratedTurnCount((count) => count + 1);
  }, []);

  return {
    showJump, setShowJump, remainingMessages, setRemainingMessages, handedOverRowId, setHandedOverRowId,
    visibleTurnCount, setVisibleTurnCount, hydratedTurnCount, setHydratedTurnCount, widenWindowForHandover,
  };
}

export function useHistoryOffset({
  route: { client, sid },
}: Pick<SessionParts, 'route'>) {
  // Turns that exist on the gateway BEFORE the window we hold. The transcript is
  // fetched newest-page-first (a long session is tens of megabytes whole), so
  // "earlier" can mean rows we have but hide, or rows we have not read yet.
  const [earlierRemaining, setEarlierRemaining] = useState(
    () => client.transcriptWindow(sid).offset,
  );

  return { earlierRemaining, setEarlierRemaining };
}

export function useHistoryRequest({
  route: { sid },
}: Pick<SessionParts, 'route'>) {
  const [loadingEarlier, setLoadingEarlier] = useState(false);
  // A failed earlier page stops the scroll mark until the reader retries.
  const [earlierFailed, setEarlierFailed] = useState(false);
  const [earlierRetry, setEarlierRetry] = useState<'waiting' | 'ready' | null>(null);
  const earlierDelay = useRef(1000);
  // The session that a late earlier page must still belong to.
  const earlierSidRef = useRef(sid);
  const resetHistoryRequest = useCallback((sessionId: string) => {
    earlierDelay.current = 1000;
    earlierSidRef.current = sessionId;
  }, []);

  return {
    loadingEarlier, setLoadingEarlier, earlierFailed, setEarlierFailed, earlierRetry, setEarlierRetry,
    earlierDelay, earlierSidRef, resetHistoryRequest,
  };
}

export function useFollowState() {
  const jumpPagingRef = useRef<{ id: string; index: number; attempted: boolean } | null>(null);
  const outlineLandingRef = useRef<{ seat: () => void; expires: number } | null>(null);
  const scrollAnchorRef = useRef<ScrollAnchor | null>(null);
  const scrollRef = useRef<HTMLDivElement>(null);
  // A native glide owns its position until it reaches the exact turn geometry.
  const outlineGlidingRef = useRef(false);
  const transcriptRef = useRef<HTMLDivElement>(null);
  // One user activation, one post-commit reveal. Keeping this as state (rather than
  // calling scrollToEnd inside send) lets React mount the prompt or queue row before
  // the scroller measures its new end.
  const [submitScrollRequest, setSubmitScrollRequest] = useState(0);
  // While the browser owns that smooth movement, the ordinary follow correctors must
  // stand down: one eager `auto` write cancels CSSOM smooth scrolling outright.
  const submitScrollActiveRef = useRef(false);
  const disclosureScrollFrameRef = useRef<number | null>(null);
  const scrollMetricsFrameRef = useRef<number | null>(null);
  // A rotation has one terminal scroll write: keep observers and stale scroll
  // events from competing with that write until it has landed.
  const rotationRestorePendingRef = useRef(false);
  // The SSE effect installs its current queue drain here. Rotation invokes it one
  // paint before restoring the captured scroll anchor, so the restore targets the
  // final streamed transcript rather than the pre-rotation body.
  const flushRunningTurnEventsBeforeRotationRestoreRef = useRef<(() => void) | null>(null);
  // Last measured height of the scroller itself, so a box that shrinks under a
  // parked reader can hand the lost pixels back (see the ResizeObserver below).
  const viewportHeightRef = useRef<number | null>(null);
  // The shell (window / visual viewport) height, so a scroller resize can be told
  // apart from a keyboard or rotation: same shell, different scroller = the
  // composer autosized.
  const shellHeightRef = useRef<number | null>(null);
  // Scroll ownership is explicit: a pin is one correction, never a timed fight with
  // the browser's layout or the reader's finger.
  const followingRef = useRef(true);
  // A wake after a real absence owes the reader the newest turn, not the pixel
  // they left on. The wake pins immediately, but the catch-up transcript lands
  // one round trip later and grows the scroller under them — so the intent has
  // to survive until that data arrives.
  const resumePinRef = useRef(false);
  const showJumpRef = useRef(false);
  const remainingMessagesRef = useRef(0);
  // Empty room above the transcript. It takes the height of turns that land above the
  // reader, so they can mount in a flick: see `ScrollBallast`.
  const ballastRef = useRef<HTMLDivElement>(null);

  // INFINITE SCROLL. A mark above the oldest bubble loads earlier turns when it
  // comes within LOAD_EARLIER_MARGIN of the screen. The observer is made again
  // after each load: its first report measures the mark where the load left it,
  // so a page too short to push the mark away loads the next one. It waits for
  // the opening sheet and for the ramp to mount the window, or one sight of the
  // mark would reveal the whole held history before its rows had any height.
  const checkEarlierRef = useRef<(() => void) | null>(null);

  return {
    jumpPagingRef, outlineLandingRef, scrollAnchorRef, scrollRef, outlineGlidingRef, transcriptRef,
    submitScrollRequest, setSubmitScrollRequest, submitScrollActiveRef, disclosureScrollFrameRef,
    scrollMetricsFrameRef, rotationRestorePendingRef, flushRunningTurnEventsBeforeRotationRestoreRef,
    viewportHeightRef, shellHeightRef, followingRef, resumePinRef, showJumpRef, remainingMessagesRef,
    ballastRef, checkEarlierRef,
  };
}

export function useReadingPlace({
  route: { client, sid, fresh },
  conversation: { draftMessageId },
}: Pick<SessionParts, 'route' | 'conversation'>) {
  // A cold open stays covered until its first transcript page has been placed. A
  // cached re-entry still runs the same positioning pass, but paints immediately.
  const placeKey = JSON.stringify(['transcript', client.base, sid]);
  const [restoring, setReadingPlace] = useState<TranscriptPlace | null>(() => fresh ? null : readPlace(placeKey));
  const [jumpTarget, setJumpTarget] = useState<string | null>(() => restoring?.id ?? null);
  // Until the opening window is mounted. A turn that mounts later mounts near a reader's line.
  const [isOpeningAtEnd, setOpeningAtEnd] = useState(!fresh && !restoring);
  // A highlighted range needs its row even after the async reveal has finished.
  const [searchHit, setSearchHit] = useState<{ id: string; pending: boolean } | null>(null);
  const revealTarget = searchHit?.pending ? searchHit.id : null;
  const initialScrollPendingRef = useRef(!fresh);
  // Replaying the layout effect must not re-arm the opening pin for a reader
  // who has already scrolled away from the bottom.
  const placedVisitRef = useRef(`${sid}\u0000${String(fresh)}\u0000${draftMessageId}`);

  return {
    placeKey, restoring, setReadingPlace, jumpTarget, setJumpTarget, searchHit, setSearchHit, revealTarget,
    initialScrollPendingRef, placedVisitRef, isOpeningAtEnd, setOpeningAtEnd,
  };
}
