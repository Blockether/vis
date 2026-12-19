import { useRef } from 'react';
import type { Rect } from '../lib/zoom-pan';

const clamp = (value: number, min: number, max: number) => Math.min(max, Math.max(min, value));

/** Keep the frame in fractions of the original picture across resizes. */
export function CropFrame({ area, onChange }: { area: Rect; onChange: (area: Rect) => void }) {
  const drag = useRef<{ id: number; x: number; y: number; handle: string; start: Rect } | null>(null);
  return (
    <div
      role="group"
      aria-label="Crop frame"
      className="absolute inset-0 touch-none overflow-hidden"
      onPointerDown={(event) => {
        if (drag.current) return;
        event.preventDefault();
        event.currentTarget.setPointerCapture(event.pointerId);
        drag.current = {
          id: event.pointerId, x: event.clientX, y: event.clientY,
          handle: (event.target as HTMLElement).dataset.handle ?? '', start: area,
        };
      }}
      onLostPointerCapture={() => { drag.current = null; }}
      onPointerMove={(event) => {
        const d = drag.current;
        if (!d || d.id !== event.pointerId) return;
        const { width, height } = event.currentTarget.getBoundingClientRect();
        const dx = (event.clientX - d.x) / width;
        const dy = (event.clientY - d.y) / height;
        const a = d.start;
        if (!d.handle) {
          onChange({ ...a, x: clamp(a.x + dx, 0, 1 - a.width), y: clamp(a.y + dy, 0, 1 - a.height) });
          return;
        }
        const minW = Math.min(0.25, 44 / width);
        const minH = Math.min(0.25, 44 / height);
        const right = a.x + a.width;
        const bottom = a.y + a.height;
        const x = d.handle.includes('w') ? clamp(a.x + dx, 0, right - minW) : a.x;
        const y = d.handle.includes('n') ? clamp(a.y + dy, 0, bottom - minH) : a.y;
        onChange({
          x, y,
          width: (d.handle.includes('e') ? clamp(right + dx, x + minW, 1) : right) - x,
          height: (d.handle.includes('s') ? clamp(bottom + dy, y + minH, 1) : bottom) - y,
        });
      }}
    >
      <div
        className="absolute grid cursor-move grid-cols-3 grid-rows-3 border border-white shadow-[0_0_0_100vmax_rgb(0_0_0/0.55)]"
        style={{ left: area.x * 100 + '%', top: area.y * 100 + '%', width: area.width * 100 + '%', height: area.height * 100 + '%' }}
      >
        {Array.from({ length: 9 }, (_, i) => <span key={i} className="pointer-events-none border border-white/25" />)}
        {['nw', 'ne', 'sw', 'se'].map((handle) => (
          <span key={handle} data-handle={handle} className="absolute grid size-10 place-items-center"
            style={{
              cursor: handle + '-resize',
              top: handle[0] === 'n' ? -20 : 'calc(100% - 20px)',
              left: handle[1] === 'w' ? -20 : 'calc(100% - 20px)',
            }}>
            <span className="pointer-events-none size-3 border border-black bg-white" />
          </span>
        ))}
      </div>
    </div>
  );
}
