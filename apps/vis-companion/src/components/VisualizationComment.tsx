import { useLayoutEffect, useRef, useState } from 'react';
import { MENU_WIDTH } from './ui/menu-sizes';
import { layoutViewport } from '../lib/viewport-metrics';
import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { hasHardwarePointer } from '../lib/pointer';
import type { VisualPick } from '../lib/visualization-selection';
import { TrashIcon } from './icons';
import { DraftEditor } from './ReviewDraft';
import { Button } from './ui/button';
import { Popover, PopoverContent } from './ui/popover';

export function VisualizationComment({ pick, frame, box, change, close, remove }: {
  pick: VisualPick;
  frame: HTMLIFrameElement;
  box: { left: number; top: number; bottom: number };
  change: (comment: string) => void;
  close: () => void;
  remove: () => void;
}) {
  const panel = useRef<HTMLDivElement>(null);
  const [at, setAt] = useState<MenuPosition | null>(null);
  useLayoutEffect(() => {
    const node = panel.current;
    if (!node) return;
    const place = () => {
      const viewport = layoutViewport();
      const rect = frame.getBoundingClientRect();
      const clampY = (y: number) => Math.max(0, Math.min(viewport.height, rect.top + y));
      setAt(menuPosition({
        top: clampY(box.top), bottom: clampY(box.bottom), right: rect.left + box.left + MENU_WIDTH,
      }, MENU_WIDTH, viewport, node.offsetHeight));
    };
    place();
    const observer = typeof ResizeObserver === 'undefined' ? null : new ResizeObserver(place);
    observer?.observe(node);
    window.addEventListener('scroll', place, true);
    window.addEventListener('resize', place);
    return () => {
      observer?.disconnect();
      window.removeEventListener('scroll', place, true);
      window.removeEventListener('resize', place);
    };
  }, [frame, box]);

  const cancel = pick.comment ? close : remove;
  return (
    <Popover open onOpenChange={cancel}>
      <PopoverContent ref={panel} size="menu" label={pick.label} at={at} className="comment-panel overflow-y-auto rounded-none">
        <DraftEditor
          memoryId={`visualization:${pick.variant}:${pick.path}`}
          label="Element comment"
          // A tap selects an element. The keyboard waits for a tap on the field.
          isFocusedOnOpen={hasHardwarePointer()}
          saved={pick.comment}
          submitLabel={pick.comment ? 'Save' : 'Comment'}
          maxLength={2000}
          action={pick.comment && (
            <Button nativeClick type="button" variant="ghost" size="icon" className="enabled:hover:text-err-ink" onClick={remove}
              aria-label="Remove selection" title="Remove selection">
              <TrashIcon className="size-(--vis-icon-action)" />
            </Button>
          )}
          onSave={async body => {
            if (body) change(body);
            else remove();
            return {status: 'saved'};
          }}
          onCancel={cancel}
          onClose={close}
        />
      </PopoverContent>
    </Popover>
  );
}
