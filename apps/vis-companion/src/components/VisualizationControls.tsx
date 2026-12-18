import { useState } from 'react';
import type { VisualControls, VisualEdit, VisualField } from '../lib/visualization-settings';
import { SettingsHeader, SettingsItemList } from '../screens/settings/SettingsSection';
import { ViewOptionsIcon } from './icons';
import { Button } from './ui/button';
import { Input } from './ui/input';
import { RangeSlider } from './ui/range-slider';
import { Switch } from './ui/switch';
import { Text } from './ui/text';
import { Toggle } from './ui/toggle';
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

export function VisualizationControls({ view, edit, inline }: {
  view: VisualControls;
  edit: (edit: VisualEdit) => void;
  inline: boolean;
}) {
  const [open, setOpen] = useState(false);
  if (!view.groups.length && view.variants.length < 2) return null;
  return (
    <div className="max-h-[45dvh] shrink-0 overflow-auto border-b border-edge">
      <div className={`flex min-h-11 items-center gap-2 py-1 pl-2 ${inline ? 'pr-12' : 'pr-2'}`}>
        {view.variants.length > 1 && (
          <Choices label="Variant" value={String(view.active)}
            options={view.variants.map((label, index) => ({ label, value: String(index) }))}
            change={value => edit({ variant: Number(value) })} />
        )}
        {view.groups.length > 0 && (
          <Toggle className="ml-auto" pressed={open} onPressedChange={setOpen}
            aria-label="Design settings" aria-expanded={open} title="Design settings">
            <ViewOptionsIcon className="size-4" />
          </Toggle>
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
