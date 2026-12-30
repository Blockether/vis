import { useEffect, useLayoutEffect, useRef, useState } from 'react';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import { layoutViewport } from '@/lib/viewport-metrics';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { hasHardwarePointer } from '@/lib/pointer';
import type { VisualPick } from '@/lib/visualization-selection';
import { Button } from '@/components/Button/Button';
import { CloseIcon } from '@/components/Icons/Icons';
import { iconSize } from '@/lib/ui/classes';
import { DraftEditor } from '@/components/DraftEditor/DraftEditor';
import { Popover, PopoverContent } from '@/components/Popover/Popover';

export function VisualizationComment({ pick, members, unselect, frame, box, change, close }: {
  pick: VisualPick;
  members: VisualPick[];
  unselect: (path: string) => void;
  frame: HTMLIFrameElement;
  box: { left: number; top: number; bottom: number };
  change: (comment: string) => void;
  close: () => void;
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

  useEffect(() => {
    const outside = (event: PointerEvent) => {
      if (event.target !== frame && event.target instanceof Node && !panel.current?.contains(event.target)) close();
    };
    document.addEventListener('pointerdown', outside, true);
    return () => document.removeEventListener('pointerdown', outside, true);
  }, [close, frame]);
  return (
    <Popover open onOpenChange={close}>
      <PopoverContent passive ref={panel} size="menu" label={pick.label} at={at} className="comment-panel overflow-y-auto rounded-none">
        <div className="flex gap-(--layout-xs) overflow-x-auto pb-(--layout-sm)">
          {members.map(item => (
            <div key={item.path} title={item.label}
              className="flex min-h-6 max-w-full shrink-0 items-center gap-(--layout-hairline) border border-accent-ink pl-(--layout-xs)">
              <code className="type-control-caption casing-heading emphasis-strong text-accent-ink">{item.path.split(' > ').at(-1)?.split(/[:#]/)[0]}</code>
              <span className="flex min-w-0 type-selection-label text-muted">(<span className="max-w-16 truncate">{item.label}</span>)</span>
              <span className="inline-flex shrink-0 items-center text-accent-ink">
                <Button variant="plain" className="inline-flex size-6 items-center justify-center enabled:hover:opacity-(--hover-opacity) app-focus-ring" nativeClick type="button" aria-label={`Unselect ${item.label}`}
                  onClick={() => unselect(item.path)}><CloseIcon className={iconSize.chip} /></Button>
              </span>
            </div>
          ))}
        </div>
        <DraftEditor
          memoryId={`visualization:${pick.variant}:${pick.path}`}
          label="Element comment"
          // A tap selects an element. The keyboard waits for a tap on the field.
          isFocusedOnOpen={hasHardwarePointer()}
          saved={pick.comment}
          submitLabel={pick.comment ? 'Save' : 'Comment'}
          maxLength={2000}
          onSave={async body => {
            if (body) change(body);
            return {status: 'saved'};
          }}
          onCancel={close}
          onClose={close}
        />
      </PopoverContent>
    </Popover>
  );
}
