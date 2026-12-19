import { useState } from 'react';
import type { VisualControls, VisualEdit, VisualField } from '../lib/visualization-settings';
import { SettingsHeader, SettingsItemList } from '../screens/settings/SettingsSection';
import { ChevronIcon, DropdownChevronIcon, MessageIcon, ViewOptionsIcon } from './icons';
import { Button } from './ui/button';
import { DropdownMenu } from './ui/dropdown-menu';
import { Input } from './ui/input';
import { RangeSlider } from './ui/range-slider';
import { Switch } from './ui/switch';
import { Text } from './ui/text';
import { ToggleGroup, ToggleGroupItem } from './ui/toggle-group';

function Choices({ label, value, options, change }: {
  label: string;
  value: string;
  options: { label: string; value: string }[];
  change: (value: string) => void;
}) {
  return (
    <ToggleGroup type="single" aria-label={label} value={value} onValueChange={change}>
      {options.map(option => (
        <ToggleGroupItem key={option.value} value={option.value} className="rounded-none">
          <span className="truncate">{option.label}</span>
        </ToggleGroupItem>
      ))}
    </ToggleGroup>
  );
}

function Control({ field, change }: { field: VisualField; change: (value: VisualField['value']) => void }) {
  switch (field.type) {
    case 'toggle':
      return <Switch label={field.label} checked={field.value} onCheckedChange={change} />;
    case 'select':
      return <Choices {...field} change={change} />;
    case 'color':
      return (
        <div className="flex items-center gap-2">
          <Text variant="meta" className="uppercase">{field.value}</Text>
          <Input type="color" aria-label={field.label} className="w-12"
            inputClassName="h-7 cursor-pointer rounded-none p-0.5 [&::-webkit-color-swatch-wrapper]:p-0 [&::-webkit-color-swatch]:border-0"
            value={field.value} onChange={event => change(event.currentTarget.value)} />
        </div>
      );
    case 'range':
      return (
        <div className="flex w-52 max-w-full items-center gap-3">
          <RangeSlider aria-label={field.label} min={field.min} max={field.max} step={field.step}
            value={field.value} className="flex-1" onChange={event => change(event.currentTarget.valueAsNumber)} />
          <Text variant="meta" className="tabular-nums">{field.value}{field.unit}</Text>
        </div>
      );
  }
}

export function VisualizationControls({ view, edit, prepare }: {
  view: VisualControls;
  edit: (edit: VisualEdit) => void;
  prepare?: () => void;
}) {
  const [open, setOpen] = useState(false);
  const count = view.variants.length;
  const move = (offset: number) => edit({ variant: (view.active + offset + count) % count });
  if (!view.groups.length && count < 2 && !prepare) return null;
  return (
    <div className={`max-h-[45dvh] w-full shrink-0 border-t border-edge ${open ? 'overflow-auto' : 'overflow-clip'}`}>
      <div className="grid min-h-11 grid-cols-[2.75rem_minmax(0,1fr)_2.75rem] items-center">
        {prepare && (
          <Button variant="ghost" size="icon" className="size-11 justify-self-center"
            aria-label="Add to prompt" title="Add to prompt" onClick={prepare}>
            <MessageIcon className="size-4" />
          </Button>
        )}
        {count > 1 && (
          <nav aria-label="Variant" className="col-start-2 row-start-1 flex min-w-0 items-center justify-center">
            <Button variant="ghost" size="icon" className="size-11" aria-label="Previous variant" onClick={() => move(-1)}>
              <ChevronIcon back className="size-3" />
            </Button>
            <DropdownMenu
              label="Choose variant"
              className="min-w-0 border-0 bg-transparent px-1 text-meta text-white hover:bg-transparent hover:text-accent-ink"
              icon={<>
                <span className="shrink-0 tabular-nums text-muted">{view.active + 1} / {count}</span>
                <span className="truncate" aria-live="polite">{view.variants[view.active]}</span>
                <DropdownChevronIcon className="size-3 shrink-0" />
              </>}
              items={view.variants.map((label, index) => ({ id: String(index), label, checked: index === view.active }))}
              onSelect={id => edit({ variant: Number(id) })}
            />
            <Button variant="ghost" size="icon" className="size-11" aria-label="Next variant" onClick={() => move(1)}>
              <ChevronIcon className="size-3" />
            </Button>
          </nav>
        )}
        {view.groups.length > 0 && (
          <Button variant="ghost" size="icon" className="col-start-3 row-start-1 size-11 aria-expanded:text-accent-ink"
            onClick={() => setOpen(!open)} aria-label="Design settings" aria-expanded={open} title="Design settings">
            <ViewOptionsIcon className="size-4" />
          </Button>
        )}
      </div>
      {open && view.groups.map(group => (
        <SettingsItemList key={group.id} className="border-t border-edge pb-1">
          <SettingsHeader action={<Button variant="ghost" size="sm" onClick={() => edit({ group: group.id, reset: true })}>Reset</Button>}>
            <Text variant="heading" className="min-w-0 flex-1 truncate">{group.label || 'Design settings'}</Text>
          </SettingsHeader>
          {group.fields.map(field => (
            <div key={field.id} className="flex min-h-9 flex-wrap items-center justify-between gap-x-3 px-3 sm:px-4">
              <Text variant="label" className="min-w-0 break-words">{field.label}</Text>
              <Control field={field} change={value => edit({ group: group.id, field: field.id, value })} />
            </div>
          ))}
        </SettingsItemList>
      ))}
    </div>
  );
}
