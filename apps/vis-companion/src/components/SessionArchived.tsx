import { ArchiveIcon, ArchiveRestoreIcon } from 'lucide-react';
import { Button } from '@/components/ui/button';

type ArchivedProps = {
  archivedAt?: number | null;
  isUnarchiving: boolean;
  error?: string | null;
  onUnarchive: () => void;
};

const date = new Intl.DateTimeFormat('en-US', { month: 'short', day: 'numeric', year: 'numeric' });
const clock = new Intl.DateTimeFormat('en-GB', { hour: '2-digit', minute: '2-digit' });

export function SessionArchivedBar({ archivedAt, isUnarchiving, error, onUnarchive }: ArchivedProps) {
  const at = archivedAt == null ? null : new Date(archivedAt);
  return (
    // As low as the session header. A long error can still make it grow.
    <div
      data-archived-bar
      className="box-content flex pane-header-height items-center gap-(--layout-gap) border-t border-edge bg-panel-2 px-(--layout-edge) face-app text-dialog-foreground"
    >
      <ArchiveIcon aria-hidden className="size-(--vis-icon-row) shrink-0 text-accent-ink" />
      <div className="flex min-w-0 flex-1 flex-wrap items-baseline gap-x-(--layout-gap)">
        <div role="status" aria-label="Archived" className="type-detail text-dialog-hint">
          {at && (
            <time dateTime={at.toISOString()}>
              {date.format(at)} · {clock.format(at)}
            </time>
          )}
        </div>
        {error && <p role="alert" className="min-w-0 break-words type-detail text-err-ink">{error}</p>}
      </div>
      <Button
        size="inline"
        className="shrink-0 gap-(--layout-xs) rounded-none blockether-dark:border-accent-ink blockether-dark:bg-accent-ink"
        disabled={isUnarchiving}
        onClick={onUnarchive}
      >
        <ArchiveRestoreIcon aria-hidden className="size-(--vis-icon-chip)" />
        {isUnarchiving ? 'Unarchiving…' : 'Unarchive'}
      </Button>
    </div>
  );
}
