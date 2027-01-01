import type { ReactNode } from 'react';
import type { Selection } from '@/lib/browser-annotations';

export function AnnotationDock({ target, scale = 1, children }: {
  target: Selection['rect'] | null;
  scale?: number;
  children: ReactNode;
}) {
  const x = target && (target.x + target.width / 2) * scale;
  const y = target && (target.y + target.height) * scale + 6;
  return (
    <div className="pointer-events-none absolute inset-0 overflow-hidden [container-type:size]">
      <div className="pointer-events-auto absolute flex max-h-[65%] w-[calc(100%_-_1rem)] max-w-80 border border-edge bg-panel shadow-float"
        style={{
          visibility: target === null ? 'hidden' : undefined,
          left: x == null ? '50%' : `clamp(min(10.5rem, 50%), ${x}px, max(50%, 100% - 10.5rem))`,
          top: y == null ? undefined : `clamp(6px, ${y}px, 100% - 6px)`,
          bottom: y == null ? 'var(--layout-md)' : undefined,
          translate: y == null ? '-50% 0' : `-50% min(0px, 100cqh - clamp(6px, ${y}px, 100cqh - 6px) - 6px - 100%)`,
        }}>
        {children}
      </div>
    </div>
  );
}
