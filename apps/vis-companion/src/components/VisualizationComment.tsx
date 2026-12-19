import type { MenuPosition } from '../lib/anchored-menu';
import type { VisualPick } from '../lib/visualization-selection';
import { TrashIcon } from './icons';
import { DraftEditor } from './ReviewDraft';
import { Button } from './ui/button';
import { Popover, PopoverContent } from './ui/popover';

export function VisualizationComment({ pick, at, change, close, remove }: {
  pick: VisualPick;
  at: MenuPosition;
  change: (comment: string) => void;
  close: () => void;
  remove: () => void;
}) {
  return (
    <Popover open onOpenChange={close}>
      <PopoverContent size="menu" label={pick.label} at={at} className="comment-panel overflow-y-auto rounded-none">
        <DraftEditor
          memoryId={`visualization:${pick.id}`}
          label="Element comment"
          saved={pick.comment}
          submitLabel={pick.comment ? 'Save' : 'Comment'}
          maxLength={2000}
          action={(
            <Button type="button" variant="ghost" size="icon" className="size-7 after:size-7" onClick={remove}
              aria-label="Remove selection" title="Remove selection">
              <TrashIcon className="size-3.5" />
            </Button>
          )}
          onSave={async body => {
            change(body);
            return {status: 'saved'};
          }}
          onClose={close}
        />
      </PopoverContent>
    </Popover>
  );
}
