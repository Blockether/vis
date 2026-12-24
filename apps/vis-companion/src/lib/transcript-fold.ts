import { useLayoutEffect, useRef } from 'react';

/** The full height of a body, and how much of it is gone now. */
type Held = { full: number; lost: number };

type Hold = {
  bodies: Map<HTMLElement, Held>;
  /** Start again from the place where the reader is now. */
  seat: () => void;
  trim: () => void;
};

const holds = new WeakMap<HTMLElement, Hold>();

// When the last turn shrinks, the browser clamps scrollTop. Let the space
// below the turn absorb the change until the reader scrolls up or the body grows back.
function holdPosition(body: HTMLElement) {
  const feed = body.closest<HTMLElement>('[role="feed"]');
  const viewport = feed?.closest<HTMLElement>('[data-keeps-reading-position]');
  if (!feed || !viewport) return;
  const height = body.getBoundingClientRect().height;
  const roomBelow = () => viewport.scrollHeight - viewport.clientHeight - viewport.scrollTop;
  const active = holds.get(feed);
  if (active) {
    // A second change can interrupt a partial reopen, or follow a first one.
    const full = Math.max(height, active.bodies.get(body)?.full ?? 0);
    active.bodies.set(body, { full, lost: full });
    active.seat();
    return;
  }
  if (roomBelow() >= height) return;
  let start = 0;
  let below = 0;
  let minimum = 0;
  let trimmed = 0;
  const bodies = new Map([[body, { full: height, lost: height }]]);
  const trim = () => {
    if (holds.get(feed) !== hold) return;
    trimmed = Math.max(trimmed, start - viewport.scrollTop);
    let space = 0;
    for (const { lost } of bodies.values()) space += lost;
    if (!bodies.size || trimmed >= space - below) {
      holds.delete(feed);
      bodies.clear();
      viewport.removeEventListener('scroll', trim);
      delete feed.dataset.teamFold;
      feed.style.removeProperty('--team-fold-min');
      feed.style.removeProperty('--team-fold-space');
      return;
    }
    feed.style.setProperty('--team-fold-min', `${minimum - trimmed}px`);
    feed.style.setProperty('--team-fold-space', `${space}px`);
  };
  const seat = () => {
    start = viewport.scrollTop;
    below = roomBelow();
    minimum = feed.getBoundingClientRect().height - below;
    trimmed = 0;
    trim();
  };
  const hold: Hold = { bodies, seat, trim };
  holds.set(feed, hold);
  feed.dataset.teamFold = '';
  viewport.addEventListener('scroll', trim);
  seat();
}

/** Keep only the space that `body` lost. A body at its full height again needs none. */
function settlePosition(body: HTMLElement, isGone: boolean) {
  const feed = body.closest<HTMLElement>('[role="feed"]');
  const active = feed ? holds.get(feed) : undefined;
  const held = active?.bodies.get(body);
  if (!active || !held) return;
  held.lost = isGone ? 0 : held.full - body.getBoundingClientRect().height;
  if (held.lost < 1) active.bodies.delete(body);
  active.trim();
}

/** Keeps the place of the reader while a body of the transcript changes its height. */
export function useTranscriptFold() {
  const fold = useRef<HTMLDivElement>(null);
  const held = useRef<HTMLDivElement | null>(null);
  // A layout effect still finds the body in its feed.
  useLayoutEffect(() => () => {
    if (held.current) settlePosition(held.current, true);
  }, []);
  return {
    fold,
    /** Call before the body can get shorter. */
    hold: () => {
      held.current = fold.current;
      if (fold.current) holdPosition(fold.current);
    },
    /** Call when the body stands at its new height. */
    settle: () => {
      if (fold.current) settlePosition(fold.current, false);
    },
  };
}
