import { useState, type CSSProperties } from 'react';
import { CheckIcon, CloseIcon, PlusIcon } from '../icons';
import { Button } from './button';
import { Input } from './input';
import { RangeSlider } from './range-slider';
import { cn } from '@/lib/utils';

const channels = ['Red', 'Green', 'Blue'];

function channelValue(hex: string, index: number, value: number) {
  const start = index * 2 + 1;
  return hex.slice(0, start) + value.toString(16).padStart(2, '0') + hex.slice(start + 2);
}

function ColourEditor({ color, onApply, onClose }: {
  color: string;
  onApply: (value: string) => void;
  onClose: () => void;
}) {
  const [hex, setHex] = useState(color);
  const valid = /^#?[0-9a-f]{6}$/i.test(hex);
  const preview = valid ? '#' + hex.replace(/^#/, '').toLowerCase() : color;
  return (
    <div role="group" aria-label="Custom colour settings" className="min-w-0 basis-full bg-input face-app type-control-detail text-white"
      onKeyDown={(event) => {
        if (event.key === 'Escape') {
          event.stopPropagation();
          onClose();
        }
      }}>
      {channels.map((name, index) => {
        const value = parseInt(preview.slice(1 + index * 2, 3 + index * 2), 16);
        const gradient = `linear-gradient(to right, ${channelValue(preview, index, 0)}, ${channelValue(preview, index, 255)})`;
        return (
          <div key={name} className="flex items-center gap-3">
            <span className="w-4 text-dialog-hint">{name[0]}</span>
            <RangeSlider aria-label={name} min={0} max={255} value={value}
              className="min-h-8 flex-1 mouse:min-h-6"
              style={{ '--range-gradient': gradient } as CSSProperties}
              onChange={(event) => setHex(channelValue(preview, index, event.currentTarget.valueAsNumber))} />
            <span className="w-7 text-right figures-table">{value}</span>
          </div>
        );
      })}
      <div className="flex min-h-11 items-center gap-4">
        <span className="size-5 shrink-0 border border-edge-strong" style={{ backgroundColor: preview }} />
        <Input aria-label="Hex colour" value={hex} aria-invalid={!valid} spellCheck={false}
          inputClassName="face-app casing-heading" onChange={(event) => setHex(event.currentTarget.value)}
          onKeyDown={(event) => {
            if (event.key === 'Enter' && valid) {
              event.preventDefault();
              onApply(preview);
            }
          }} />
        <Button nativeClick size="icon" variant="ghost" aria-label="Cancel colour" onClick={onClose}><CloseIcon /></Button>
        <Button nativeClick size="icon" variant="ghost" aria-label="Apply colour" disabled={!valid} onClick={() => onApply(preview)}><CheckIcon /></Button>
      </div>
    </div>
  );
}

// The editor wraps onto a new line in the same row as its trigger.
export function ColorPicker({ color, onColor, label, presets }: {
  color: string;
  onColor: (value: string) => void;
  label: string;
  presets?: readonly { value: string; label: string }[];
}) {
  const [open, setOpen] = useState(false);
  const custom = !presets?.some((pen) => pen.value === color);
  const apply = (value: string) => {
    setOpen(false);
    onColor(value);
  };
  return (
    <>
      <div className={cn('flex min-w-0 items-center gap-3', presets && 'flex-1')}>
        {!presets && <span className="face-app type-control-caption casing-heading">{color}</span>}
        <Button nativeClick variant="plain" aria-label={label} title={label} aria-expanded={open}
          onClick={() => setOpen(!open)}
          className="grid shrink-0 place-items-center text-dialog-hint hover:text-accent-ink aria-expanded:text-accent-ink">
          {custom ? <span className="size-5 border border-edge-strong" style={{ backgroundColor: color }} /> : <PlusIcon className="size-5" />}
        </Button>
        {presets && (
          <div role="group" aria-label="Pen colours" className="flex min-w-0 flex-1 flex-wrap justify-between gap-2">
            {presets.map((pen) => (
              <Button key={pen.value} variant="plain" nativeClick aria-label={pen.label + ' pen'} title={pen.label}
                aria-pressed={color === pen.value} onClick={() => apply(pen.value)}
                className="size-5 shrink-0 border border-edge-strong aria-pressed:outline aria-pressed:outline-1 aria-pressed:outline-offset-2 aria-pressed:outline-white"
                style={{ backgroundColor: pen.value }} />
            ))}
          </div>
        )}
      </div>
      {open && <ColourEditor key={color} color={color} onApply={apply} onClose={() => setOpen(false)} />}
    </>
  );
}
