import { useState, type PointerEvent } from 'react';
import type { Selection } from '@/components/DesktopPage/DesktopPage';

function point(event: PointerEvent<HTMLDivElement>) {
  const rect = event.currentTarget.getBoundingClientRect();
  const x = Math.round(Math.max(0, Math.min(rect.width, event.clientX - rect.left)));
  const y = Math.round(Math.max(0, Math.min(rect.height, event.clientY - rect.top)));
  return { x, y };
}

// Embedded pages on the web cannot expose their DOM to Vis. Pick a viewport region instead.
export function BrowserRegion({ select, scale }: { scale: number; select: (area: Selection) => void }) {
  const [start, setStart] = useState<ReturnType<typeof point>>();
  const [end, setEnd] = useState<ReturnType<typeof point>>();
  const box = start && end && {
    left: Math.min(start.x, end.x), top: Math.min(start.y, end.y),
    width: Math.abs(start.x - end.x), height: Math.abs(start.y - end.y),
  };
  return (
    <div className="absolute inset-0 cursor-crosshair touch-none"
      onPointerDown={(event) => {
        event.currentTarget.setPointerCapture(event.pointerId);
        setStart(point(event));
        setEnd(point(event));
      }}
      onPointerMove={(event) => { if (start) setEnd(point(event)); }}
      onPointerCancel={() => setStart(undefined)}
      onPointerUp={(event) => {
        if (!box) return;
        const { clientWidth, clientHeight } = event.currentTarget;
        const px = (value: number) => Math.round(value / scale);
        select({
          label: box.width || box.height ? `Area ${px(box.width)} × ${px(box.height)}` : 'Point',
          path: `viewport(x=${px(box.left)}, y=${px(box.top)}, width=${px(box.width)}, height=${px(box.height)}) of ${px(clientWidth)} × ${px(clientHeight)}`,
        });
      }}>
      {box && <div className="pointer-events-none absolute border border-accent-edge bg-accent/20" style={box} />}
    </div>
  );
}
