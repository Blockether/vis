import { ArchiveIcon } from 'lucide-react';
import { Button } from '@/components/ui/button';
import { Dialog, DialogContent } from '@/components/ui/dialog';

type ArchivedProps = {
  isUnarchiving: boolean;
  /** Why the last Unarchive failed. */
  error?: string | null;
  onUnarchive: () => void;
};

/** Says, in the middle of the session, that the session was archived while it was open. */
export function SessionArchivedDialog({ isUnarchiving, error, onUnarchive, onClose }: ArchivedProps & { onClose: () => void }) {
  return (
    <Dialog
      variant="fit"
      within="session"
      onOpenChange={onClose}
      // A notice, not a sheet: it stands in the middle on a phone too, over a dimmed session.
      className="items-center bg-black/40 px-4"
    >
      <DialogContent
        title="Session archived"
        onClose={onClose}
        manageFocus
        className="border border-dialog-edge pt-0 pb-0 shadow-float starting:translate-y-2"
      >
        <div className="space-y-3 p-3 font-mono text-ui text-dialog-foreground">
          <p>This session was archived. Unarchive it to keep working.</p>
          {error && (
            <p role="alert" className="text-err-ink">
              {error}
            </p>
          )}
          <div className="flex justify-end">
            <Button size="sm" autoFocus disabled={isUnarchiving} onClick={onUnarchive}>
              {isUnarchiving ? 'Unarchiving…' : 'Unarchive'}
            </Button>
          </div>
        </div>
      </DialogContent>
    </Dialog>
  );
}

/** Stands where the composer stands while the session is archived. */
export function SessionArchivedBar({ isUnarchiving, error, onUnarchive }: ArchivedProps) {
  return (
    <div className="flex min-h-11 items-center gap-2 border border-field-edge bg-panel-2 px-3 font-mono text-ui text-dialog-hint mouse:min-h-9">
      <ArchiveIcon aria-hidden className="size-4 shrink-0" />
      <span role={error ? 'alert' : undefined} className={`min-w-0 flex-1 truncate ${error ? 'text-err-ink' : ''}`}>
        {error ?? 'Archived'}
      </span>
      <Button size="sm" variant="outline" disabled={isUnarchiving} onClick={onUnarchive}>
        {isUnarchiving ? 'Unarchiving…' : 'Unarchive'}
      </Button>
    </div>
  );
}
