import { useRef } from 'react';
import { Button } from './ui/button';
import { Spinner } from './ui/spinner';
import { CheckIcon, CloseIcon, FlipVerticalIcon, FlipIcon, RotateLeftIcon } from './icons';
import type { Rect } from '../lib/zoom-pan';

const clamp = (value: number, min: number, max: number) => Math.min(max, Math.max(min, value));

export const initialCrop = { turns: 0, horizontal: false, vertical: false, ratio: 0 };
type Options = typeof initialCrop;

// A vertical reflection is a half turn followed by a horizontal reflection.
export function cropTransform({ turns, horizontal, vertical }: Options) {
  return { turns: (turns + (vertical ? 2 : 0)) % 4, flipped: horizontal !== vertical };
}

function CropSeparator() {
  return (
    <span role="separator" aria-orientation="vertical"
      className="pointer-events-none -mx-2 h-5 w-px shrink-0 bg-edge-strong @min-[360px]:-mx-2.5 @min-[400px]:-mx-3" />
  );
}

export function CropTools({ options, change, area, onChange, imageRef, cancel, apply, busy }: {
  cancel: () => void;
  apply: () => Promise<void>;
  busy: boolean;
  options: Options;
  change: (next: Options) => void;
  area: Rect;
  onChange: (area: Rect) => void;
  imageRef: React.RefObject<HTMLImageElement | null>;
}) {
  const { ratio, turns, horizontal, vertical } = options;
  function fit(next: Options) {
    change(next);
    const image = imageRef.current;
    if (!next.ratio || !image?.naturalWidth) return;
    const aspect = (next.turns % 2 ? 1 / next.ratio : next.ratio) * image.naturalHeight / image.naturalWidth;
    const width = Math.min(1, aspect, Math.sqrt(area.width * area.height * aspect));
    const height = width / aspect;
    onChange({
      width, height,
      x: clamp(area.x + (area.width - width) / 2, 0, 1 - width),
      y: clamp(area.y + (area.height - height) / 2, 0, 1 - height),
    });
  }
  return (
    <div role="group" aria-label="Crop options"
      className="absolute bottom-1 left-1/2 flex h-10 -translate-x-1/2 cursor-default items-center gap-4 bg-panel px-2 type-crop-options @min-[360px]:px-3 @min-[360px]:gap-5 @min-[400px]:gap-6">
      <Button size="icon" variant="outline" aria-label="Cancel crop" title="Cancel crop" disabled={busy} onClick={cancel}>
        <CloseIcon className="size-4" />
      </Button>
      <CropSeparator />
      <div className="flex items-center gap-1 @min-[360px]:gap-2 @min-[400px]:gap-4">
        {([['Free', 0], ['1:1', 1], ['4:3', 4 / 3], ['16:9', 16 / 9]] as const).map(([label, value]) => (
          <Button key={label} variant="plain" aria-label={label} aria-pressed={ratio === value}
            className="min-w-8 aria-pressed:text-accent-ink aria-pressed:underline underline-offset-4"
            onClick={() => fit({ ...options, ratio: value })}>{label}</Button>
        ))}
      </div>
      <div className="flex items-center icon-row [--layout-icon-gap:1rem] @min-[360px]:[--layout-icon-gap:1.25rem] @min-[400px]:[--layout-icon-gap:1.5rem]">
        <Button size="icon" variant="outline" aria-label="Flip horizontally" title="Flip horizontally"
          aria-pressed={horizontal} className="aria-pressed:text-accent-ink"
          onClick={() => change({ ...options, horizontal: !horizontal })}><FlipIcon /></Button>
        <Button size="icon" variant="outline" aria-label="Flip vertically" title="Flip vertically"
          aria-pressed={vertical} className="aria-pressed:text-accent-ink"
          onClick={() => change({ ...options, vertical: !vertical })}><FlipVerticalIcon /></Button>
        <Button size="icon" variant="outline" aria-label="Rotate left" title="Rotate left"
          onClick={() => fit({ ...options, turns: (turns + 1) % 4, horizontal: vertical, vertical: horizontal })}><RotateLeftIcon /></Button>
      </div>
      <CropSeparator />
      <Button size="icon" aria-label="Apply crop" title="Apply crop" disabled={busy} onClick={() => void apply()}>
        {busy ? <Spinner /> : <CheckIcon className="size-4" />}
      </Button>
    </div>
  );
}

/** Keep the frame in fractions of the original picture across resizes. */
export function CropFrame({ area, onChange, options = initialCrop }: { options?: Options; area: Rect; onChange: (area: Rect) => void }) {
  const { turns, flipped } = cropTransform(options);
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
        const { ratio } = options;
        const bounds = event.currentTarget.getBoundingClientRect();
        const width = turns % 2 ? bounds.height : bounds.width;
        const height = turns % 2 ? bounds.width : bounds.height;
        let dx = (event.clientX - d.x) * (flipped ? -1 : 1);
        let dy = event.clientY - d.y;
        for (let i = 0; i < turns; i++) [dx, dy] = [-dy, dx];
        dx /= width;
        dy /= height;
        const a = d.start;
        if (!d.handle) {
          onChange({ ...a, x: clamp(a.x + dx, 0, 1 - a.width), y: clamp(a.y + dy, 0, 1 - a.height) });
          return;
        }
        const minW = Math.min(0.25, 44 / width);
        const minH = Math.min(0.25, 44 / height);
        const right = a.x + a.width;
        const bottom = a.y + a.height;
        if (ratio) {
          const west = d.handle.includes('w');
          const north = d.handle.includes('n');
          const max = Math.min((west ? right : 1 - a.x) / a.width, (north ? bottom : 1 - a.y) / a.height);
          const min = Math.min(max, Math.max(minW / a.width, minH / a.height));
          const dw = (west ? -dx : dx) / a.width;
          const dh = (north ? -dy : dy) / a.height;
          const factor = clamp(1 + (Math.abs(dw) > Math.abs(dh) ? dw : dh), min, max);
          const w = a.width * factor;
          const h = a.height * factor;
          onChange({ x: west ? right - w : a.x, y: north ? bottom - h : a.y, width: w, height: h });
          return;
        }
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
              cursor: ((handle === 'nw' || handle === 'se') !== (!!(options.turns % 2) !== flipped)) ? 'nwse-resize' : 'nesw-resize',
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
