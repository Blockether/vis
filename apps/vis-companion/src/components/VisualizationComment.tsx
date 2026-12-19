import type { MenuPosition } from '../lib/anchored-menu';
import type { VisualPick } from '../lib/visualization-selection';
import { SendIcon, TrashIcon } from './icons';
import { Button } from './ui/button';
import { Popover, PopoverContent } from './ui/popover';
import { Textarea } from './ui/textarea';

export function VisualizationComment({ pick, at, change, close, remove }: {
  pick: VisualPick;
  at: MenuPosition;
  change: (comment: string) => void;
  close: () => void;
  remove: () => void;
}) {
  return (
    <Popover open onOpenChange={close}>
      <PopoverContent passive size="menu" label="Element comment" at={at} className="rounded-none bg-input"
        onKeyDown={event => {
          event.stopPropagation();
          if (event.key === 'Escape') close();
        }}>
        <div className="flex items-center gap-2 pl-2 font-mono text-meta text-dialog-hint">
          <span className="min-w-0 flex-1 truncate">{pick.label}</span>
          <Button variant="ghost" size="icon" className="size-7 after:size-7" onClick={remove}
            aria-label="Remove selection" title="Remove selection">
            <TrashIcon className="size-3.5" />
          </Button>
        </div>
        <div className="flex items-end">
          <Textarea autoFocus rows={2} maxLength={2000} aria-label="Element comment" placeholder="What should change?"
            className="min-h-0 min-w-0 flex-1 resize-none rounded-none border-0 px-2 py-1 text-ui focus-visible:ring-0"
            value={pick.comment} onChange={event => change(event.currentTarget.value)}
            onKeyDown={event => {
              if (event.key !== 'Enter' || event.shiftKey || event.nativeEvent.isComposing) return;
              event.preventDefault();
              close();
            }} />
          <Button variant="ghost" size="icon" className="size-7 self-end text-accent-ink after:size-7"
            aria-label="Save comment" title="Save comment" onClick={close}>
            <SendIcon className="size-3.5" />
          </Button>
        </div>
      </PopoverContent>
    </Popover>
  );
}
