import type { VisualPick } from '../lib/visualization-selection';
import { useState } from 'react';
import type { VisualControls, VisualEdit, VisualField } from '../lib/visualization-settings';
import { SettingsItemList } from '../screens/settings/SettingsSection';
import { ChevronIcon, FullScreenIcon, SelectIcon, UndoIcon, MessageIcon, ViewOptionsIcon } from './icons';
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
    <ToggleGroup className="rounded-none" variant="compact" type="single" aria-label={label} value={value} onValueChange={change}>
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
      return <Switch size="sm" label={field.label} checked={field.value} onCheckedChange={change} />;
    case 'select':
      return <Choices {...field} change={change} />;
    case 'color':
      return (
        <div className="flex items-center gap-2">
          <Text variant="meta" size="compact" className="uppercase">{field.value}</Text>
          <Input size="none" type="color" aria-label={field.label} className="w-7"
            inputClassName="block h-4 w-full cursor-pointer rounded-none p-0 [&::-webkit-color-swatch-wrapper]:p-0 [&::-webkit-color-swatch]:border-0"
            value={field.value} onChange={event => change(event.currentTarget.value)} />
        </div>
      );
    case 'range':
      return (
        <div className="flex w-40 max-w-full items-center gap-2">
          <RangeSlider aria-label={field.label} min={field.min} max={field.max} step={field.step}
            value={field.value} className="min-h-7! flex-1" onChange={event => change(event.currentTarget.valueAsNumber)} />
          <Text variant="meta" size="compact" className="tabular-nums">{field.value}{field.unit}</Text>
        </div>
      );
  }
}

type SelectionProps = {
  prepare?: () => void;
  picking: boolean;
  picks: VisualPick[];
  togglePicking: () => void;
};

function SelectionActions({ prepare, picking, picks, togglePicking }: SelectionProps) {
  return (
    <div className="flex">
      {prepare && (
        <>
          <Button variant="ghost" size="icon" className="size-8 after:size-8"
            aria-label="Add to prompt" title="Add to prompt" onClick={prepare} disabled={picking && !picks.length}>
            <MessageIcon className="size-3.5" />
          </Button>
          <Button variant="ghost" size="icon" className="size-8 after:size-8 aria-pressed:text-accent-ink"
            aria-label="Select elements" title="Select elements" aria-pressed={picking} onClick={togglePicking}>
            <SelectIcon className="size-3.5" />
          </Button>
        </>
      )}
    </div>
  );
}

function SelectionStatus({ picks }: { picks: VisualPick[] }) {
  return (
    <div role="status" className="flex min-h-7 items-center gap-2 border-t border-edge px-3 font-mono text-meta text-dialog-hint">
      {picks.length ? (
        <>
          <span className="shrink-0 text-accent-ink">{picks.length} / 12</span>
          <span className="truncate">{picks.map(pick => pick.label).join(', ')}</span>
        </>
      ) : 'Select elements in the preview, then add to prompt'}
    </div>
  );
}

export function VisualizationControls({ view, edit, prepare, expand, picking, picks, togglePicking }: SelectionProps & {
  view: VisualControls;
  edit: (edit: VisualEdit) => void;
  expand?: () => void;
}) {
  const [open, setOpen] = useState(false);
  const count = view.variants.length;
  const single = view.groups.length === 1 ? view.groups[0] : undefined;
  const reset = (group: number) => (
    <Button variant="ghost" size="icon" className="size-8 after:size-8" aria-label="Reset" title="Reset"
      onClick={() => edit({ group, reset: true })}>
      <UndoIcon className="size-3.5" />
    </Button>
  );
  const move = (offset: number) => edit({ variant: (view.active + offset + count) % count });
  if (!view.groups.length && count < 2 && !prepare && !expand) return null;
  return (
    <div role="group" aria-label="Visualization controls" className={`max-h-[45dvh] w-full shrink-0 border-t border-edge ${open ? 'overflow-auto' : 'overflow-clip'}`}>
      <div className="grid min-h-8 grid-cols-[1fr_minmax(0,auto)_1fr] items-center">
        <SelectionActions prepare={prepare} picking={picking} picks={picks} togglePicking={togglePicking} />
        {count > 1 && (
          <nav aria-label="Variant" className="col-start-2 row-start-1 flex min-w-0 items-center justify-center">
            <Button variant="ghost" size="icon" className="size-8 after:size-8" aria-label="Previous variant" onClick={() => move(-1)}>
              <ChevronIcon back className="size-3" />
            </Button>
            <DropdownMenu
              label="Choose variant"
              className="min-w-0 gap-1 border-0 bg-transparent p-0 font-normal text-meta leading-none text-white after:content-none sm:p-0 enabled:hover:bg-transparent enabled:hover:text-accent-ink"
              icon={<>
                <span className="shrink-0 tabular-nums text-muted">{view.active + 1} / {count}</span>
                <span className="truncate" aria-live="polite">{view.variants[view.active]}</span>
                <ChevronIcon open className="size-3 shrink-0" />
              </>}
              items={view.variants.map((label, index) => ({ id: String(index), label, checked: index === view.active }))}
              onSelect={id => edit({ variant: Number(id) })}
            />
            <Button variant="ghost" size="icon" className="size-8 after:size-8" aria-label="Next variant" onClick={() => move(1)}>
              <ChevronIcon className="size-3" />
            </Button>
          </nav>
        )}
        <div className="col-start-3 row-start-1 flex justify-end">
          {open && single && reset(single.id)}
          {view.groups.length > 0 && (
            <Button variant="ghost" size="icon" className="size-8 after:size-8 aria-expanded:text-accent-ink"
              onClick={() => setOpen(!open)} aria-label="Design settings" aria-expanded={open} title="Design settings">
              <ViewOptionsIcon className="size-3.5" />
            </Button>
          )}
          {expand && (
            <Button variant="ghost" size="icon" className="size-8 after:size-8"
              aria-label="Expand visualization" title="Expand visualization" onClick={expand}>
              <FullScreenIcon className="size-3.5" />
            </Button>
          )}
        </div>
      </div>
      {picking && <SelectionStatus picks={picks} />}
      {open && view.groups.map(group => (
        <SettingsItemList key={group.id} className="border-t border-edge">
          {!single && (
            <div className="flex items-center justify-between pl-3">
              <Text variant="label" size="compact" className="min-w-0 truncate">{group.label || 'Design settings'}</Text>
              {reset(group.id)}
            </div>
          )}
          {group.fields.map(field => (
            <div key={field.id} className="flex min-h-7 flex-wrap items-center justify-between gap-x-2 px-3">
              <Text variant="meta" ink="inherit" size="compact" className="min-w-0 break-words">{field.label}</Text>
              <Control field={field} change={value => edit({ group: group.id, field: field.id, value })} />
            </div>
          ))}
        </SettingsItemList>
      ))}
    </div>
  );
}
