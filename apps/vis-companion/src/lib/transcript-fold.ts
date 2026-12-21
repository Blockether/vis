import { useEffect, useRef } from 'react';

type Hold = {
  heights: Map<HTMLElement, number>;
  trim: () => void;
  release: (body: HTMLElement) => void;
};

const holds = new WeakMap<HTMLElement, Hold>();

// When the last turn shrinks, the browser clamps scrollTop. Let the space
// below the turn absorb the fold until the reader scrolls up or reopens it.
function holdPosition(body: HTMLElement) {
  const feed = body.closest<HTMLElement>('[role="feed"]');
  const viewport = feed?.closest<HTMLElement>('[data-keeps-reading-position]');
  if (!feed || !viewport) return;
  const height = body.getBoundingClientRect().height;
  const active = holds.get(feed);
  if (active) {
    // A second close can interrupt a partial reopen.
    active.heights.set(body, Math.max(height, active.heights.get(body) ?? 0));
    active.trim();
    return () => active.release(body);
  }
  const start = viewport.scrollTop;
  const below = viewport.scrollHeight - viewport.clientHeight - start;
  if (below >= height) return;
  const minimum = feed.getBoundingClientRect().height - below;
  const heights = new Map([[body, height]]);
  let trimmed = 0;
  const trim = () => {
    if (holds.get(feed) !== hold) return;
    trimmed = Math.max(trimmed, start - viewport.scrollTop);
    let space = 0;
    for (const size of heights.values()) space += size;
    if (!heights.size || trimmed >= space - below) {
      holds.delete(feed);
      heights.clear();
      viewport.removeEventListener('scroll', trim);
      delete feed.dataset.teamFold;
      feed.style.removeProperty('--team-fold-min');
      feed.style.removeProperty('--team-fold-space');
      return;
    }
    feed.style.setProperty('--team-fold-min', `${minimum - trimmed}px`);
    feed.style.setProperty('--team-fold-space', `${space}px`);
  };
  const hold = { heights, trim, release: (element: HTMLElement) => {
    heights.delete(element);
    trim();
  } };
  holds.set(feed, hold);
  feed.dataset.teamFold = '';
  viewport.addEventListener('scroll', trim);
  trim();
  return () => hold.release(body);
}

export function useTranscriptFold() {
  const fold = useRef<HTMLDivElement>(null);
  const release = useRef<(() => void) | undefined>(undefined);
  const opened = () => {
    release.current?.();
    release.current = undefined;
  };
  useEffect(() => opened, []);
  return {
    fold, opened,
    closing: () => {
      if (fold.current) release.current = holdPosition(fold.current);
    },
  };
}
