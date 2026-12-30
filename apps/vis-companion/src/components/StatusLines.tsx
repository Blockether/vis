import { CloseButton } from '@/components/ui/button';
import { FOOTER_TITLE } from '@/components/ui/classes';
import { keepKeyboard } from '../lib/keyboard';
import { ProgressMeter, ProgressRing } from './ProgressMeter';
import { PhaseToggle } from './PhaseToggle';

/** One thing that runs or failed beside the session. */
export type StatusLine = {
  /** Unique in the list. It keeps the line in place while its text changes. */
  id: string;
  text: string;
  /** `failed` has no bar and no dots. */
  state: 'running' | 'failed';
  /** From 0 to 1. Without it a running line ends in dots. */
  progress?: number;
  /** False if another control already announces the same text. */
  isAnnounced?: boolean;
  /** Shows the button that hides the line. */
  onDismiss?: () => void;
};

function Line({ id, text, state, progress, isAnnounced = true, onDismiss }: StatusLine) {
  const isFailed = state === 'failed';
  const shown = isFailed ? undefined : progress;
  const hasMeter = shown !== undefined;
  return (
    <div
      data-status-line={id}
      className={`col-span-full grid grid-cols-subgrid items-center border-b border-edge footer-row-height edge-inner sm:border-field-edge sm:last:border-b-0 ${FOOTER_TITLE} ${isFailed ? 'text-err-ink' : 'text-vis-message'}`}
    >
      <span role={isAnnounced ? 'status' : undefined} title={text} className={`min-w-0 truncate ${hasMeter ? '' : 'col-span-2'}`}>
        {text}{!isFailed && !hasMeter && '...'}
      </span>
      {hasMeter && <ProgressMeter value={shown} label={text} />}
      {(hasMeter || onDismiss) && (
        <span className="col-start-3 flex items-center justify-end gap-(--layout-xs)">
          {hasMeter && <span aria-hidden="true" className="figures-table">{Math.round(shown * 100)}%</span>}
          {onDismiss && <CloseButton type="button" size="sm" aria-label="Dismiss notice" onMouseDown={keepKeyboard} onClick={onDismiss} />}
        </span>
      )}
    </div>
  );
}

/** The running lines as one ring in the running line. It opens the lines under it. */
export function StatusToggle({ lines, open, onOpenChange, listId }: {
  lines: readonly StatusLine[];
  open: boolean;
  onOpenChange: (open: boolean) => void;
  listId: string;
}) {
  const known = lines.flatMap(({ progress }) => progress ?? []);
  const announced = lines.filter((line) => line.isAnnounced !== false);
  const label = lines.map(({ text, progress }) => progress === undefined ? text : `${text}, ${Math.round(progress * 100)}%`).join('; ');
  return (
    <>
      <PhaseToggle label={label} open={open} onOpenChange={onOpenChange} listId={listId}>
        <ProgressRing value={known.length ? known.reduce((sum, value) => sum + value, 0) / known.length : undefined} />
      </PhaseToggle>
      {/* The folded lines are silent, so their text is announced here. */}
      {!open && announced.length > 0 && <span className="sr-only" role="status">{announced.map((line) => line.text).join('; ')}</span>}
    </>
  );
}

/** Lines above the composer in the style of the phase line. All bars share their start and end. */
export function StatusLines({ lines }: { lines: readonly StatusLine[] }) {
  if (!lines.length) return null;
  return (
    <div className="grid w-full min-w-0 grid-cols-[auto_minmax(0,1fr)_auto] gap-x-(--layout-gap) max-sm:bg-ink sm:border sm:border-b-0 sm:border-field-edge">
      {lines.map((line) => <Line key={line.id} {...line} />)}
    </div>
  );
}
