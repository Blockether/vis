import type { ReactNode } from 'react';
import { TimeLabel } from './time-label';

/**
 * The right end of a phase line: the queue, the iteration and the clock, with a divider between them.
 * The status of the line reads the phase aloud, so only the queue control is in the accessibility tree.
 */
export function PhaseMeta({ iteration, time, queue }: { iteration?: number; time: string | null; queue?: ReactNode }) {
  const meta = (
    <>
      {iteration ? <TimeLabel aria-hidden="true" transcript className="ml-auto shrink-0 text-code-duration">I{iteration}</TimeLabel> : null}
      {time ? (
        <TimeLabel aria-hidden="true" clock transcript divided={!!iteration} className={iteration ? 'shrink-0' : 'ml-auto shrink-0'}>{time}</TimeLabel>
      ) : null}
    </>
  );
  if (!queue) return meta;
  return (
    <span data-slot="phase-meta" className="ml-auto flex shrink-0 items-center gap-(--layout-gap)">
      {queue}
      {(iteration || time) && (
        <span className="flex items-center gap-(--layout-gap) border-l border-code-duration/40 pl-(--layout-sm)">{meta}</span>
      )}
    </span>
  );
}
