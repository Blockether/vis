import { useLayoutEffect, useRef } from 'react';
import { followEnd, isAtBottom, isCorrectionEcho } from '../lib/reading-position';
import { applyScrollAnchorGrowth, scrollAnchorFor } from '../lib/viewport';

// Append-only lists share the session's reading position math, without its
// virtualized history, disclosure gestures or running-turn handover.
export function useListTranscript(revision: object | undefined) {
  const ref = useRef<HTMLDivElement>(null);
  const column = useRef<HTMLOListElement>(null);
  const follow = useRef(true);
  const correctedTop = useRef(-1);
  const anchor = useRef<ReturnType<typeof scrollAnchorFor>>(null);

  function onScroll() {
    const view = ref.current;
    if (!view || isCorrectionEcho(view, correctedTop.current)) return;
    correctedTop.current = -1;
    follow.current = isAtBottom(view, 2);
    anchor.current = !follow.current && column.current ? scrollAnchorFor(view, column.current) : null;
  }

  useLayoutEffect(() => {
    const view = ref.current;
    const rows = column.current;
    if (!view || !rows) {
      correctedTop.current = -1;
      anchor.current = null;
      return;
    }
    function settle() {
      if (!view || !rows || !rows.isConnected) return;
      if (follow.current) {
        anchor.current = null;
        if (followEnd(view)) correctedTop.current = view.scrollTop;
      } else {
        const before = view.scrollTop;
        applyScrollAnchorGrowth(view, anchor.current);
        if (view.scrollTop !== before) correctedTop.current = view.scrollTop;
        anchor.current = scrollAnchorFor(view, rows);
      }
    }
    settle();
    const observer = new ResizeObserver(settle);
    observer.observe(view);
    observer.observe(rows);
    return () => observer.disconnect();
  }, [revision]);
  function setFollowing(value: boolean) { follow.current = value; }
  return { ref, column, setFollowing, onScroll };
}
