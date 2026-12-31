import { Separator } from '@/components/Separator/Separator';
import type { ReactNode } from 'react';
import { TimeLabel } from '@/components/TimeLabel/TimeLabel';

/**
 * The right end of a phase line: the controls, the iteration and the clock, with a divider between them.
 * The status of the line reads the phase aloud, so only the controls are in the accessibility tree.
 */
export function PhaseMeta({ iteration, time, controls }: { iteration?: number; time: string | null; controls?: ReactNode }) {
  const meta = (
    <>
      {iteration ? <TimeLabel aria-hidden="true" transcript className="ml-auto shrink-0 text-code-duration">I{iteration}</TimeLabel> : null}
      {time ? (
        <TimeLabel aria-hidden="true" clock transcript divided={!!iteration} className={iteration ? 'shrink-0' : 'ml-auto shrink-0'}>{time}</TimeLabel>
      ) : null}
    </>
  );
  if (!controls) return meta;
  return (
    <span data-slot="phase-meta" className="ml-auto flex shrink-0 items-center gap-(--layout-gap)">
      {controls}
      {(iteration || time) && (
        <>
          <Separator decorative />
          {meta}
        </>
      )}
    </span>
  );
}
