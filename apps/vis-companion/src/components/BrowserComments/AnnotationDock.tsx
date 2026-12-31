import { useRef, useState, type ReactNode } from 'react';
import { DragHandleIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import type { Selection } from '@/lib/browser-annotations';

type Point = { x: number; y: number };

export function AnnotationDock({ target, scale = 1, children }: {
  target?: Selection['rect'] | null;
  scale?: number;
  children: ReactNode;
}) {
  const editor = target !== undefined;
  const box = useRef<HTMLDivElement>(null);
  const drag = useRef<Point | null>(null);
  const [offset, move] = useState<Point>();
  const half = editor ? '12.5rem' : '9.5rem';
  const x = offset?.x ?? (target && (target.x + target.width / 2) * scale);
  const y = offset?.y ?? (target && (target.y + target.height) * scale + 12);
  return (
    <div className={`pointer-events-none absolute inset-0 [container-type:size] ${editor ? 'bottom-[calc(var(--height-md)+2*var(--layout-md))]' : ''}`}>
      <div ref={box} className={`pointer-events-auto absolute flex max-h-[65%] w-[calc(100%_-_1rem)] border border-edge bg-panel shadow-float ${editor ? 'max-w-96' : 'max-w-72'}`}
        style={{
          left: x == null ? '50%' : `clamp(min(${half}, 50%), ${x}px, max(50%, 100% - ${half}))`,
          top: y == null ? undefined : `clamp(8px, ${y}px, 100% - 8px)`,
          bottom: y == null ? 'var(--layout-md)' : undefined,
          translate: y == null ? '-50% 0' : `-50% clamp(-100%, min(0px, 100cqh - clamp(8px, ${y}px, 100cqh - 8px) - 8px - 100%), 0px)`,
        }}>
        <Button size="icon" variant="ghost" aria-label={editor ? "Move annotation editor" : "Move annotation bar"} title="Drag to move · Double-click to reset"
          className="h-auto shrink-0 cursor-grab touch-none self-stretch text-muted active:cursor-grabbing"
          onDoubleClick={() => move(undefined)}
          onPointerDown={event => {
            if (event.button !== 0 || !box.current) return;
            const rect = box.current.getBoundingClientRect();
            drag.current = { x: event.clientX - rect.x - rect.width / 2, y: event.clientY - rect.y };
            event.currentTarget.setPointerCapture(event.pointerId);
          }}
          onLostPointerCapture={() => { drag.current = null; }}
          onPointerMove={event => {
            const panel = box.current?.parentElement;
            if (!drag.current || !panel || !box.current) return;
            const rect = panel.getBoundingClientRect();
            move({ x: event.clientX - rect.x - drag.current.x,
              y: Math.min(rect.height - box.current.offsetHeight - 8, event.clientY - rect.y - drag.current.y) });
          }}>
          <DragHandleIcon />
        </Button>
        {children}
      </div>
    </div>
  );
}
