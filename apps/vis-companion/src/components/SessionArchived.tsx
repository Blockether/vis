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
    <div className="flex items-center gap-(--layout-control) border-t border-edge bg-panel-2 px-(--layout-lg) py-(--layout-md) face-app type-copy text-dialog-foreground">
      <ArchiveIcon aria-hidden className="size-(--vis-icon-row) shrink-0 text-accent-ink" />
      <div className="min-w-0 flex-1">
        <div role="status" aria-label="Archived" className="type-detail text-dialog-hint">
          {at && (
            <time dateTime={at.toISOString()}>
              {date.format(at)} · {clock.format(at)}
            </time>
          )}
        </div>
        {error && <p role="alert" className="break-words type-detail text-err-ink">{error}</p>}
      </div>
      <Button
        className="inline-flex h-9 shrink-0 items-center gap-(--layout-gap) rounded-none px-(--layout-wide) type-copy emphasis-heading sm:px-(--layout-wide) blockether-dark:border-accent-ink blockether-dark:bg-accent-ink"
        disabled={isUnarchiving}
        onClick={onUnarchive}
      >
        <ArchiveRestoreIcon aria-hidden className="size-(--vis-icon-row)" />
        {isUnarchiving ? 'Unarchiving…' : 'Unarchive'}
      </Button>
    </div>
  );
}
