import { useRef, useState, type CSSProperties, type PointerEvent } from 'react';
import { Select } from '@/components/Select/Select';
import { PipetteIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';
import { RangeSlider } from '@/components/RangeSlider/RangeSlider';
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

type Format = 'HEX' | 'RGB' | 'HSL';

function channels(format: Exclude<Format, 'HEX'>, hsv: HSV) {
  if (format === 'RGB') {
    const hex = toHex(hsv);
    return [1, 3, 5].map(i => parseInt(hex.slice(i, i + 2), 16));
  }
  const lightness = hsv.value * (1 - hsv.saturation / 2);
  const span = Math.min(lightness, 1 - lightness);
  const saturation = span ? (hsv.value - lightness) / span : 0;
  return [hsv.hue, saturation * 100, lightness * 100];
}

function fromChannels(format: Exclude<Format, 'HEX'>, values: number[], lastHue: number): HSV {
  if (format === 'RGB') {
    return fromHex('#' + values.map(value => value.toString(16).padStart(2, '0')).join(''), lastHue);
  }
  const [hue, saturation, lightness] = values;
  const light = lightness / 100;
  const value = light + saturation / 100 * Math.min(light, 1 - light);
  return { hue, value, saturation: value ? clamp(2 * (1 - light / value)) : 0 };
}

const formats = ['HEX', 'RGB', 'HSL'] as const;
const formatOptions = formats.map(value => ({ value, label: value }));
const fieldInk = 'h-6 py-0 px-(--layout-xs) text-center figures-table focus:ring-(length:--focus-thin-width) focus:ring-accent-edge';

function ChannelFields({ format, hsv, onChange }: {
  format: Exclude<Format, 'HEX'>;
  hsv: HSV;
  onChange: (next: HSV) => void;
}) {
  const values = channels(format, hsv);
  const labels = format === 'RGB' ? ['Red', 'Green', 'Blue'] : ['Hue degrees', 'Saturation percent', 'Lightness percent'];
  return labels.map((label, index) => (
    <ChannelField key={label} label={label} caption={format[index]} value={Math.round(values[index])}
      max={format === 'RGB' ? 255 : index === 0 ? 360 : 100}
      unit={format === 'RGB' ? '' : index === 0 ? '°' : '%'}
      hsv={hsv} onRestore={onChange}
      onValue={next => {
        const updated = [...values];
        updated[index] = next;
        onChange(fromChannels(format, updated, hsv.hue));
      }} />
  ));
}

function ChannelField({ label, caption, value, max, unit, hsv, onValue, onRestore }: {
  label: string;
  caption: string;
  value: number;
  max: number;
  unit: string;
  hsv: HSV;
  onValue: (next: number) => void;
  onRestore: (previous: HSV) => void;
}) {
  const [draft, setDraft] = useState<string | null>(null);
  const original = useRef(hsv);
  const text = draft ?? String(value);
  const valid = (entry: string) => /^\d{1,3}$/.test(entry) && Number(entry) <= max;
  function change(next: string) {
    setDraft(next);
    if (valid(next)) onValue(Number(next));
  }
  return (
    <label className="grid min-w-0 flex-1 gap-(--layout-xs) text-center">
      <Input aria-label={label} inputMode="numeric" role="spinbutton" value={text}
        aria-valuemin={0} aria-valuemax={max} aria-valuenow={value}
        title={label + ' (0–' + max + ')'} aria-invalid={!valid(text)} inputClassName={fieldInk}
        onFocus={event => {
          original.current = hsv;
          event.currentTarget.select();
        }}
        onBlur={() => {
          if (!valid(text)) onRestore(original.current);
          setDraft(null);
        }}
        onKeyDown={event => {
          const input = event.currentTarget;
          if (event.key === 'Enter' || event.key === 'Escape') {
            event.preventDefault();
            if (event.key === 'Escape') onRestore(original.current);
            input.blur();
            return;
          }
          if (event.key !== 'ArrowUp' && event.key !== 'ArrowDown') return;
          event.preventDefault();
          const step = (event.shiftKey ? 10 : 1) * (event.key === 'ArrowUp' ? 1 : -1);
          change(String(Math.max(0, Math.min(max, value + step))));
        }}
        onChange={event => change(event.currentTarget.value)} />
      <span aria-hidden="true" className="text-dialog-hint">{caption}{unit}</span>
    </label>
  );
}

function ColourEditor({ color, onColor, onPick }: {
  color: string;
  onColor: (value: string) => void;
  onPick?: () => void;
}) {
  const [format, setFormat] = useState<Format>('HEX');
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
  function point(event: PointerEvent<HTMLDivElement>, commit: boolean) {
    const rect = event.currentTarget.getBoundingClientRect();
    update({ ...hsv, saturation: clamp((event.clientX - rect.left) / rect.width),
      value: 1 - clamp((event.clientY - rect.top) / rect.height) }, commit);
  }

  return (
    <div data-slot="color-editor" role="group" aria-label="Custom colour settings" className="grid min-w-0 basis-full gap-(--layout-xs) pt-(--layout-md) bg-menu face-app type-ui text-white">
      <div role="slider" aria-label="Colour spectrum" tabIndex={0} aria-valuenow={Math.round(hsv.saturation * 100)}
        aria-valuetext={preview} aria-description="Left and right adjust saturation. Up and down adjust brightness."
        className="relative h-[clamp(3rem,15dvh,7rem)] touch-none cursor-crosshair overflow-clip focus-visible:outline focus-visible:outline-accent-edge"
        style={{ background: `linear-gradient(transparent,black),linear-gradient(to right,white,hsl(${hsv.hue} 100% 50%))` }}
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
          update({ ...hsv, saturation: clamp(hsv.saturation + dx / 100), value: clamp(hsv.value + dy / 100) }, true);
        }}>
        <span className="pointer-events-none absolute size-2.5 -translate-x-1/2 -translate-y-1/2 border border-white outline outline-1 outline-black"
          style={{ left: `clamp(6px,${100 * hsv.saturation}%,100% - 6px)`, top: `clamp(6px,${100 * (1 - hsv.value)}%,100% - 6px)` }} />
      </div>
      <div className="flex items-center gap-(--layout-md)">
        {onPick && <Button nativeClick size="icon" variant="outline" aria-label="Pick colour from image"
          className="mx-(--layout-xs)" title="Pick colour from image" onClick={onPick}><PipetteIcon className="size-(--icon-action)" /></Button>}
        <RangeSlider aria-label="Hue" min={0} max={360} value={Math.round(hsv.hue)}
          className="min-h-(--layout-inline-height) flex-1 mouse:min-h-(--layout-inline-height)" style={{ '--range-gradient': 'var(--hue-track)' } as CSSProperties}
          onPointerDown={() => { draggingHue.current = true; }}
          onPointerCancel={() => { draggingHue.current = false; setHsv(fromHex(color)); }}
          onPointerUp={(event) => {
            draggingHue.current = false;
            update({ ...hsv, hue: event.currentTarget.valueAsNumber }, true);
          }}
          onBlur={() => { draggingHue.current = false; }}
          onChange={(event) => update({ ...hsv, hue: event.currentTarget.valueAsNumber }, !draggingHue.current)} />
      </div>
      <div className="flex items-start gap-(--layout-sm) pb-(--layout-sm)">
        <span className="mt-(--layout-hairline) size-5 shrink-0 border border-edge-strong"
          style={{ backgroundColor: preview }} />
        {format === 'HEX' ? (
          <Input className="flex-1" aria-label="Hex colour" value={draft ?? preview} aria-invalid={draft !== null} spellCheck={false}
            inputClassName={cn(fieldInk, 'casing-heading text-left')} onBlur={() => setDraft(null)}
            onFocus={event => event.currentTarget.select()}
            onKeyDown={event => {
              if (event.key === 'Enter' || event.key === 'Escape') event.currentTarget.blur();
            }}
            onChange={event => {
              const text = event.currentTarget.value;
              if (/^#?[0-9a-f]{6}$/i.test(text)) update(fromHex('#' + text.replace(/^#/, ''), hsv.hue), true);
              else setDraft(text);
            }} />
        ) : (
          <ChannelFields key={format} format={format} hsv={hsv} onChange={next => update(next, true)} />
        )}
        <Select aria-label="Colour format" className="h-6 shrink-0 self-start mouse:h-6"
          options={formatOptions} value={format} onValueChange={(value: string) => {
            const next = formats.find(name => name === value);
            if (next) { setDraft(null); setFormat(next); }
          }} />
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
  if (inline) return <ColourEditor color={color} onColor={onColor} onPick={onPick} />;
  return (
    <>
      <div data-slot="color-picker" className={cn('flex min-w-0 items-center gap-(--layout-md)', presets && 'min-h-(--layout-menu-row) flex-1')}>
        {!presets && <span className="face-app type-ui casing-heading">{color}</span>}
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
