import { useState, type PointerEvent } from 'react';
import { Button } from '@/components/Button/Button';
import type { PagePin, Selection } from '@/lib/browser-annotations';

function point(event: PointerEvent<HTMLDivElement>) {
  const rect = event.currentTarget.getBoundingClientRect();
  const x = Math.round(Math.max(0, Math.min(rect.width, event.clientX - rect.left)));
  const y = Math.round(Math.max(0, Math.min(rect.height, event.clientY - rect.top)));
  return { x, y };
}

type Props = {
  scale: number;
  select: (area: Selection) => void;
  pins?: PagePin[];
  review?: boolean;
};

// Cross-origin pages without a Vis bridge can only be marked relative to their viewport.
export function BrowserRegion({ select, scale, pins = [], review }: Props) {
  const [start, setStart] = useState<ReturnType<typeof point>>();
  const [end, setEnd] = useState<ReturnType<typeof point>>();
  const area = (from: ReturnType<typeof point>, to: ReturnType<typeof point>) => ({
    left: Math.min(from.x, to.x), top: Math.min(from.y, to.y),
    width: Math.abs(from.x - to.x), height: Math.abs(from.y - to.y),
  });
  const box = start && end && area(start, end);
  const px = (value: number) => Math.round(value / scale);
  const anchor = (value: number) => `clamp(0px, ${value * scale}px, 100% - var(--height-sm))`;
  return (
    <div className={review ? 'absolute inset-0 pointer-events-none' : 'absolute inset-0 cursor-crosshair touch-none'}
      onPointerDown={(event) => {
        if (event.button !== 0 || !event.isPrimary) return;
        event.currentTarget.setPointerCapture(event.pointerId);
        setStart(point(event));
        setEnd(point(event));
      }}
      onPointerMove={(event) => { if (start) setEnd(point(event)); }}
      onPointerCancel={() => setStart(undefined)}
      onPointerUp={(event) => {
        if (!start || !event.isPrimary) return;
        setStart(undefined);
        const { clientWidth, clientHeight } = event.currentTarget;
        const picked = area(start, point(event));
        const x = px(picked.left), y = px(picked.top), width = px(picked.width), height = px(picked.height);
        select({
          label: width || height ? `Area ${width} × ${height}` : 'Selected area',
          path: `viewport(x=${x}, y=${y}, width=${width}, height=${height}) of ${px(clientWidth)} × ${px(clientHeight)}`,
          rect: { x, y, width, height },
        });
      }}>
      {box && <div className="pointer-events-none absolute border border-accent-edge bg-accent/20" style={box} />}
      {pins.map(({ index, path, rect }) => rect && (
        <Button key={index + path} size="inline" variant="ghost" aria-label={'Edit comment ' + index}
          disabled={review} className="absolute size-(--height-sm) bg-accent text-accent-foreground type-ui emphasis-heading"
          style={{ left: anchor(rect.x), top: anchor(rect.y) }}
          onPointerDown={event => event.stopPropagation()}
          onClick={() => select({ label: 'Area', pin: index, path })}>{index}</Button>
      ))}
    </div>
  );
}
