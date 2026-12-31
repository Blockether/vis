import type { ReactNode } from 'react';
import { Separator } from '@/components/Separator/Separator';
import { Button } from '@/components/Button/Button';
import { FOOTER_TITLE, iconSize } from '@/lib/ui/classes';
import { keepKeyboard } from '@/lib/keyboard';
import { ProgressMeter, ProgressRing } from '@/components/ProgressMeter/ProgressMeter';
import { CircleXIcon, RefreshIcon } from '@/components/Icons/Icons';
import { PhaseToggle } from '@/components/PhaseToggle/PhaseToggle';

/** One thing that runs or failed beside the session. */
export type StatusLine = {
  /** Unique in the list. It keeps the line in place while its text changes. */
  id: string;
  text: string;
  /** Only `running` has a bar or dots. A `notice` tells one thing in full, on more lines if needed. */
  state: 'running' | 'failed' | 'notice';
  /** From 0 to 1. Without it a running line ends in dots. */
  progress?: number;
  /** False if another control already announces the same text. */
  isAnnounced?: boolean;
  /** Shows the button that hides the line. */
  onDismiss?: () => void;
  dismissLabel?: string;
  region?: string;
  summary?: string;
  retry?: { label: string; disabled: boolean; run(): void };
  action?: { label: string; leadingIcon?: ReactNode; run(): void };
};

const statusAction = 'slant-upright h-5 min-h-5 py-0 vertical-target after:top-1/2 after:bottom-auto';

function Line({ id, text, state, progress, isAnnounced = true, onDismiss, dismissLabel, region, retry, action }: StatusLine) {
  const isFailed = state === 'failed';
  const canWrap = state === 'notice' || !!retry || !!action;
  const shown = state === 'running' ? progress : undefined;
  const hasMeter = shown !== undefined;
  return (
    <div
      data-status-line={id}
      role={region ? 'region' : undefined}
      aria-label={region}
      className={`col-span-full grid grid-cols-subgrid items-center border-b border-edge ${canWrap ? 'min-h-[calc(var(--layout-footer-height)-var(--layout-pixel))] py-(--layout-xs)' : 'footer-row-height'} edge-inner sm:border-field-edge sm:last:border-b-0 ${FOOTER_TITLE} ${isFailed ? 'text-err-ink' : 'text-vis-message'}`}
    >
      <span role={isAnnounced ? 'status' : undefined} title={text} className={`min-w-0 ${canWrap ? 'whitespace-pre-line break-words' : 'truncate'} ${hasMeter ? '' : 'col-span-2'}`}>
        {text}{state === 'running' && !hasMeter && '...'}
      </span>
      {hasMeter && <ProgressMeter value={shown} label={text} />}
      {(hasMeter || retry || action || onDismiss) && (
        <span className="col-start-3 flex items-center justify-end icon-row">
          {hasMeter && <span aria-hidden="true" className="figures-table">{Math.round(shown * 100)}%</span>}
          {retry && <Button type="button" size="sm" className={statusAction} leadingIcon={<RefreshIcon className={iconSize.mark} />}
            aria-label={retry.label} disabled={retry.disabled} onMouseDown={keepKeyboard} onClick={retry.run}>Retry</Button>}
          {action && <Button type="button" size="sm" className={statusAction} leadingIcon={action.leadingIcon}
            onMouseDown={keepKeyboard} onClick={action.run}>{action.label}</Button>}
          {onDismiss && (retry || action) && (
            <Separator />
          )}
          {onDismiss && <Button variant="close" type="button" size="sm" aria-label={dismissLabel ?? 'Dismiss notice'} onMouseDown={keepKeyboard} onClick={onDismiss} />}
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
  const failed = lines.some(line => line.state === 'failed');
  const label = lines.map(({ text, summary, progress }) => progress === undefined ? summary ?? text : `${text}, ${Math.round(progress * 100)}%`).join('; ');
  return (
    <>
      <PhaseToggle label={label} title={failed ? lines.map(line => line.text).join('; ') : label} open={open} onOpenChange={onOpenChange} listId={listId}>
        {failed ? <CircleXIcon className="size-(--icon-row) text-err-ink" /> :
          <ProgressRing value={known.length ? known.reduce((sum, value) => sum + value, 0) / known.length : undefined} />}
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
