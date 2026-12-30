import { useId, useState } from 'react';
import { APP_LOG_FILTERS, logClock, logFilterCounts, logText, shownLog, type AppLogFilter } from '@/lib/app-log';
import type { ViewLogEntry, ViewLogLevel } from '@/lib/wire.generated';
import { ChevronIcon } from '@/components/Icons/Icons';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { CopyButton } from '@/components/CopyButton/CopyButton';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { Button } from '@/components/Button/Button';
import { cn } from '@/lib/utils';

/** The ink of each level: errors and warnings stand out, debug steps back. */
const LEVEL_INK: Record<ViewLogLevel, string> = {
  debug: 'text-dialog-hint',
  info: 'text-white',
  warn: 'text-warn',
  error: 'text-err',
};

const FILTER_WORDS: Record<AppLogFilter, string> = {
  all: 'All',
  error: 'Error',
  warn: 'Warn',
  info: 'Info',
  debug: 'Debug',
};

/**
 * The columns of one entry. Every row has the same slots, so the columns line up. A
 * touch row is 44px high, so the detail control of each row is a full touch target.
 */
const ROW =
  'flex min-h-(--layout-touch-target) w-full min-w-0 items-start gap-(--layout-gap) py-(--layout-md) text-left face-app type-detail casing-original spacing-default mouse:min-h-(--height-sm) mouse:py-(--layout-xs)';

/** One entry: chevron slot, time, level, source and message; a detail opens under it in mono. */
function LogEntryRow({ entry }: { entry: ViewLogEntry }) {
  const [isOpen, setOpen] = useState(false);
  const detailId = useId();
  const columns = (
    <>
      <time className="shrink-0 figures-table text-dialog-hint" dateTime={new Date(entry.at).toISOString()}>
        {logClock(entry.at)}
      </time>
      <span className={`w-11 shrink-0 emphasis-strong ${LEVEL_INK[entry.level]}`}>{entry.level}</span>
      <span className="w-9 shrink-0 text-dialog-hint">{entry.source}</span>
      <span className={`min-w-0 flex-1 whitespace-pre-wrap break-words ${entry.level === 'error' ? 'text-err-ink' : 'text-white'}`}>
        {entry.message}
      </span>
    </>
  );
  return (
    <li
      data-log-level={entry.level}
      className={`border-l px-(--layout-md) ${entry.level === 'error' ? 'border-err bg-err-surface' : entry.level === 'warn' ? 'border-warn' : 'border-transparent'}`}
    >
      {entry.detail ? (
        <>
          <Button
            type="button"
            aria-expanded={isOpen}
            aria-controls={detailId}
            aria-label={`${isOpen ? 'Hide' : 'Show'} detail of ${entry.message}`}
            onClick={() => setOpen(!isOpen)}
            variant="plain"
            nativeClick
            // The detail action uses the same columns as a passive log row.
            className={cn('select-none app-focus-ring', ROW)}
          >
            <span className="grid h-4 w-(--layout-icon) shrink-0 place-items-center text-dialog-hint">
              <ChevronIcon open={isOpen} className="size-(--icon-mark) opacity-(--secondary-opacity)" />
            </span>
            {columns}
          </Button>
          <CollapsibleContent open={isOpen} id={detailId} className="mb-(--layout-xs) ml-(--layout-indent)">
            <pre
              tabIndex={0}
              aria-label={`Detail of ${entry.message}`}
              className="max-h-64 overflow-auto whitespace-pre border border-edge-strong bg-panel-2 p-(--layout-sm) face-app type-detail text-code-result"
            >
              {entry.detail}
            </pre>
          </CollapsibleContent>
        </>
      ) : (
        <div className={ROW}>
          <span aria-hidden className="h-4 w-(--layout-icon) shrink-0" />
          {columns}
        </div>
      )}
    </li>
  );
}

/** The log panel of an app: filters, Copy all and the entries, oldest first. */
export function AppLogPanel({
  log,
  title,
  isPane = false,
}: {
  log: readonly ViewLogEntry[];
  title: string;
  /** The log is in a dialog that fills its place, so it takes at most half of it, not a fixed height. */
  isPane?: boolean;
}) {
  const [filter, setFilter] = useState<AppLogFilter>('all');
  const counts = logFilterCounts(log);
  // A filter whose entries left the log falls back to all of them.
  const active = counts[filter] > 0 ? filter : 'all';
  const shown = shownLog(log, active);
  return (
    <section
      aria-label={`Log of ${title}`}
      data-app-log
      className={`flex min-h-0 flex-col border-b border-edge-strong bg-panel ${isPane ? 'max-h-[50%]' : ''}`}
    >
      <div className="flex flex-wrap items-center gap-(--layout-compact) px-(--layout-md) py-(--layout-sm)">
        <ToggleGroup type="single" variant="spaced" aria-label="Filter log by level" value={active} onValueChange={(value) => {
          const next = APP_LOG_FILTERS.find((item) => item === value);
          if (next) setFilter(next);
        }}>
          {APP_LOG_FILTERS.filter((one) => one === 'all' || counts[one] > 0).map((one) => (
            <ToggleGroupItem key={one} value={one}>
              {FILTER_WORDS[one]}
              <span className="emphasis-regular figures-table">{counts[one]}</span>
            </ToggleGroupItem>
          ))}
        </ToggleGroup>
        <CopyButton value={logText(shown)} label="Copy all" className="ml-auto" />
      </div>
      <ol
        aria-label="Log entries"
        className={`m-0 list-none overflow-y-auto overscroll-contain border-t border-edge-strong p-0 py-(--layout-xs) ${isPane ? 'min-h-0 flex-1' : 'max-h-72'}`}
      >
        {shown.map((entry) => (
          <LogEntryRow key={entry.seq} entry={entry} />
        ))}
      </ol>
    </section>
  );
}
