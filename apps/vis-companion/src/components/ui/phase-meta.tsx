import { TimeLabel } from './time-label';

/** The right end of a phase line: the iteration, a divider and the clock. */
export function PhaseMeta({ iteration, time }: { iteration?: number; time: string | null }) {
  return (
    <>
      {iteration ? <TimeLabel transcript className="ml-auto shrink-0 text-code-duration">I{iteration}</TimeLabel> : null}
      {time ? (
        <TimeLabel clock transcript divided={!!iteration} className={iteration ? 'shrink-0' : 'ml-auto shrink-0'}>{time}</TimeLabel>
      ) : null}
    </>
  );
}
