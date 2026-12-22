import { useRef, useState, type CSSProperties, type PointerEvent } from 'react';
import { PipetteIcon } from '../icons';
import { Button } from './button';
import { Input } from './input';
import { RangeSlider } from './range-slider';
import { cn } from '@/lib/utils';

type HSV = { hue: number; saturation: number; value: number };

function fromHex(hex: string, lastHue = 0): HSV {
  const [r, g, b] = [1, 3, 5].map(i => parseInt(hex.slice(i, i + 2), 16) / 255);
  const value = Math.max(r, g, b);
  const delta = value - Math.min(r, g, b);
  if (!delta) return { hue: lastHue, saturation: 0, value };
  const sector = value === r ? (g - b) / delta : value === g ? 2 + (b - r) / delta : 4 + (r - g) / delta;
  return { hue: (sector * 60 + 360) % 360, saturation: delta / value, value };
}

function toHex({ hue, saturation, value }: HSV) {
  return '#' + [5, 3, 1].map(offset => {
    const k = (offset + hue / 60) % 6;
    const channel = value * (1 - saturation * Math.max(0, Math.min(k, 4 - k, 1)));
    return Math.round(channel * 255).toString(16).padStart(2, '0');
  }).join('');
}

function clamp(value: number) {
  return Math.max(0, Math.min(1, value));
}

function ColourEditor({ color, onColor, onPick, wheel = false }: {
  wheel?: boolean;
  color: string;
  onColor: (value: string) => void;
  onPick?: () => void;
}) {
  const [hsv, setHsv] = useState(() => fromHex(color));
  const [draft, setDraft] = useState<string | null>(null);
  const draggingHue = useRef(false);
  const preview = toHex(hsv);
  function update(next: HSV, commit: boolean) {
    setHsv(next);
    setDraft(null);
    const hex = toHex(next);
    if (commit && hex !== color) onColor(hex);
  }
  const angle = hsv.hue * Math.PI / 180;
  // Radius is inverse HSL lightness. Pure hues sit halfway to the black rim.
  const radius = 1 - hsv.value * (1 - hsv.saturation / 2);
  function wheelColour(hue: number, distance: number): HSV {
    return { hue, saturation: clamp(2 * distance), value: clamp(2 * (1 - distance)) };
  }
  function point(event: PointerEvent<HTMLDivElement>, commit: boolean) {
    const rect = event.currentTarget.getBoundingClientRect();
    if (wheel) {
      const x = 2 * (event.clientX - rect.left) / rect.width - 1;
      const y = 2 * (event.clientY - rect.top) / rect.height - 1;
      const hue = (Math.atan2(x, -y) * 180 / Math.PI + 360) % 360;
      update(wheelColour(hue, Math.hypot(x, y)), commit);
      return;
    }
    update({ ...hsv, saturation: clamp((event.clientX - rect.left) / rect.width),
      value: 1 - clamp((event.clientY - rect.top) / rect.height) }, commit);
  }

  return (
    <div role="group" aria-label="Custom colour settings" className={cn('grid min-w-0 basis-full gap-(--layout-xs) bg-menu face-app type-control-detail text-white', wheel && 'pt-(--layout-md)')}>
      <div role="slider" aria-label="Colour spectrum" tabIndex={0} aria-valuenow={Math.round((wheel ? radius : hsv.saturation) * 100)}
        aria-valuetext={preview} aria-description={wheel ? 'Left and right adjust hue. Up and down adjust lightness.' : 'Left and right adjust saturation. Up and down adjust brightness.'}
        className={cn('relative touch-none cursor-crosshair focus-visible:outline focus-visible:outline-accent',
          wheel ? 'mx-auto aspect-square w-[min(100%,26dvh,12rem)]' : 'h-[clamp(3rem,15dvh,7rem)] overflow-clip')}
        style={wheel ? undefined : { background: `linear-gradient(transparent,black),linear-gradient(to right,white,hsl(${hsv.hue} 100% 50%))` }}
        onPointerDown={(event) => {
          if (!event.isPrimary || event.button !== 0) return;
          event.currentTarget.setPointerCapture(event.pointerId);
          point(event, false);
        }}
        onPointerMove={(event) => { if (event.currentTarget.hasPointerCapture(event.pointerId)) point(event, false); }}
        onPointerUp={(event) => { if (event.currentTarget.hasPointerCapture(event.pointerId)) point(event, true); }}
        onPointerCancel={() => setHsv(fromHex(color))}
        onKeyDown={(event) => {
          const dx = Number(event.key === 'ArrowRight') - Number(event.key === 'ArrowLeft');
          const dy = Number(event.key === 'ArrowUp') - Number(event.key === 'ArrowDown');
          if (!dx && !dy) return;
          event.preventDefault();
          update(wheel
            ? wheelColour((hsv.hue + dx + 360) % 360, radius - dy / 100)
            : { ...hsv, saturation: clamp(hsv.saturation + dx / 100), value: clamp(hsv.value + dy / 100) }, true);
        }}>
        {wheel && <span aria-hidden="true" className="pointer-events-none absolute inset-0 [clip-path:circle(50%)]"
          style={{ background: 'radial-gradient(circle closest-side, white, transparent 50%, black), var(--hue-swatch)' }} />}
        <span className="pointer-events-none absolute size-2.5 -translate-x-1/2 -translate-y-1/2 border border-white outline outline-1 outline-black"
          style={wheel ? {
            left: `${50 + 50 * radius * Math.sin(angle)}%`,
            top: `${50 - 50 * radius * Math.cos(angle)}%`,
          } : { left: `clamp(6px,${100 * hsv.saturation}%,100% - 6px)`, top: `clamp(6px,${100 * (1 - hsv.value)}%,100% - 6px)` }} />
      </div>
      {!wheel && <RangeSlider aria-label="Hue" min={0} max={360} value={Math.round(hsv.hue)}
        className="min-h-6 mouse:min-h-5" style={{ '--range-gradient': 'var(--hue-track)' } as CSSProperties}
        onPointerDown={() => { draggingHue.current = true; }}
        onPointerCancel={() => { draggingHue.current = false; setHsv(fromHex(color)); }}
        onPointerUp={(event) => {
          draggingHue.current = false;
          update({ ...hsv, hue: event.currentTarget.valueAsNumber }, true);
        }}
        onBlur={() => { draggingHue.current = false; }}
        onChange={(event) => update({ ...hsv, hue: event.currentTarget.valueAsNumber }, !draggingHue.current)} />}
      <div className="flex min-h-11 items-center gap-(--layout-md) mouse:min-h-8">
        <span className="size-5 shrink-0 border border-edge-strong" style={{ backgroundColor: preview }} />
        <Input aria-label="Hex colour" value={draft ?? preview} aria-invalid={draft !== null} spellCheck={false}
          inputClassName="face-app casing-heading" onBlur={() => setDraft(null)}
          onChange={(event) => {
            const text = event.currentTarget.value;
            if (/^#?[0-9a-f]{6}$/i.test(text)) update(fromHex('#' + text.replace(/^#/, ''), hsv.hue), true);
            else setDraft(text);
          }} />
        {onPick && <Button nativeClick size="icon" variant="ghost" aria-label="Pick colour from image"
          className="after:size-8" title="Pick colour from image" onClick={onPick}><PipetteIcon className="size-4" /></Button>}
      </div>
    </div>
  );
}

export function ColorPicker({ color, onColor, label, presets, onPick, inline = false }: {
  color: string;
  onColor: (value: string, preset?: boolean) => void;
  label: string;
  inline?: boolean;
  presets?: readonly { value: string; label: string }[];
  onPick?: () => void;
}) {
  const [open, setOpen] = useState(false);
  if (inline) return <ColourEditor wheel color={color} onColor={onColor} onPick={onPick} />;
  return (
    <>
      <div className={cn('flex min-w-0 items-center gap-(--layout-md)', presets && 'min-h-(--layout-menu-row) flex-1')}>
        {!presets && <span className="face-app type-control-caption casing-heading">{color}</span>}
        <Button nativeClick variant="plain" aria-label={label} title={label} aria-expanded={open}
          onClick={() => setOpen(!open)}
          className="size-5 shrink-0 border border-edge-strong aria-expanded:outline aria-expanded:outline-1 aria-expanded:outline-offset-2 aria-expanded:outline-white"
          style={{ background: presets && presets.some(p => p.value === color) ? 'var(--hue-swatch)' : color }} />
        {presets && (
          <div role="group" aria-label="Pen colours" className="flex min-w-0 flex-1 flex-wrap justify-between gap-(--layout-gap)">
            {presets.map((pen) => (
              <Button key={pen.value} variant="plain" nativeClick aria-label={pen.label + ' pen'} title={pen.label}
                aria-pressed={color === pen.value} onClick={() => { setOpen(false); onColor(pen.value, true); }}
                className="size-5 shrink-0 border border-edge-strong aria-pressed:outline aria-pressed:outline-1 aria-pressed:outline-offset-2 aria-pressed:outline-white"
                style={{ backgroundColor: pen.value }} />
            ))}
          </div>
        )}
      </div>
      {open && <ColourEditor color={color} onColor={onColor} onPick={onPick} />}
    </>
  );
}
