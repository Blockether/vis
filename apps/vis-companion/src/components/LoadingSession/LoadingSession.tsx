import { useEffect, useState } from 'react';

import { Button } from '@/components/Button/Button';
import { Spinner } from '@/components/Spinner/Spinner';

// Mirrors the TUI's content-loading treatment, but names BOTH phases of a cold
// open: the network has not answered yet, or a known number of recent turns is
// being mounted and positioned. The count is deliberately turns, the unit the
// session list already teaches; DOM nodes and markdown chunks are implementation.
export function LoadingSession({ ready = 0, total = 0 }: { ready?: number; total?: number }) {
  const preparing = total > 0;
  const label = preparing ? `Preparing ${Math.min(ready, total)} of ${total} recent turns…` : 'Loading recent turns…';
  return (
    <div
      // A fast open drops the veil before the label shows, so the label never flashes.
      className="flex min-h-[55vh] items-center justify-center face-app type-session-copy text-white transition-opacity delay-500 duration-(--panel-duration) starting:opacity-0 motion-reduce:duration-0"
      role="status"
      aria-label="Loading recent turns"
    >
      <Spinner />
      <span>&nbsp;&nbsp;{label}</span>
    </div>
  );
}

/** The browser gives no error for code that never comes, so offer a way out after this long. */
const LATE_SCREEN_MS = 10_000;

/** The session pane while its own code is on the way. It has the label of a pane that waits for its turns. */
export function SessionArriving() {
  const [isLate, setIsLate] = useState(false);
  useEffect(() => {
    const timer = setTimeout(() => setIsLate(true), LATE_SCREEN_MS);
    return () => clearTimeout(timer);
  }, []);
  return (
    <div className="flex h-full flex-col items-center justify-center bg-ink">
      <LoadingSession />
      {isLate && <Button type="button" onClick={() => window.location.reload()}>Reload</Button>}
    </div>
  );
}
