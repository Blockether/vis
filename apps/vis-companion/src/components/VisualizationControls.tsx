import type { VisualPick } from '../lib/visualization-selection';
import { useEffect, useRef, useState, type ReactNode } from 'react';
import type { VisualControls, VisualEdit, VisualField } from '../lib/visualization-settings';
import { SettingsItemList } from '../screens/settings/SettingsSection';
import { ChevronIcon, FullScreenIcon, SelectIcon, UndoIcon, MessageIcon, ViewOptionsIcon } from './icons';
import { Button } from './ui/button';
import { DropdownMenu } from './ui/dropdown-menu';
import { ColorPicker } from './ui/color-picker';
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
      return <ColorPicker label={field.label} color={field.value} onColor={change} />;
    case 'range':
      return (
        <div className="flex w-40 max-w-full items-center gap-(--layout-gap)">
          <RangeSlider aria-label={field.label} min={field.min} max={field.max} step={field.step}
            value={field.value} className="min-h-7! flex-1" onChange={event => change(event.currentTarget.valueAsNumber)} />
          <Text variant="meta" size="compact" className="figures-table">{field.value}{field.unit}</Text>
        </div>
      );
  }
}

/** Text as wide as its longest option, so the controls beside it stay in place. */
function SteadyText({ options, className, children }: { options: string[]; className: string; children: ReactNode }) {
  return (
    <span className={`grid grid-cols-[minmax(0,auto)] text-left ${className}`}>
      {options.map((option, index) => (
        <span key={index} aria-hidden="true" data-reserve={option}
          className="invisible col-start-1 row-start-1 h-0 truncate before:content-[attr(data-reserve)]" />
      ))}
      {children}
    </span>
  );
}

function IconPlace() {
  return <span aria-hidden="true" data-icon-place className="size-(--vis-icon-action) shrink-0" />;
}

type SelectionProps = {
  prepare?: () => void;
  picking: boolean;
  picks: VisualPick[];
  togglePicking: () => void;
};

function SelectionActions({ prepare, picking, picks, togglePicking }: SelectionProps) {
  return (
    <div className="flex icon-row">
      {prepare && (
        <>
          <Button variant="ghost" size="icon"
            aria-label="Add to prompt" title="Add to prompt" onClick={prepare} disabled={picking && !picks.length}>
            <MessageIcon className="size-(--vis-icon-action)" />
          </Button>
          <Button variant="ghost" size="icon" className="aria-pressed:text-accent-ink"
            aria-label="Select elements" title="Select elements" aria-pressed={picking} onClick={togglePicking}>
            <SelectIcon className="size-(--vis-icon-action)" />
          </Button>
          {picks.length > 0 && (
            <span aria-live="polite" title={picks.map(pick => pick.label).join(', ')}
              className="self-center face-app type-media-caption figures-table text-accent-ink">
              {picks.length}<span className="sr-only"> selected</span>
            </span>
          )}
        </>
      )}
    </div>
  );
}

function VariantPicker({ view, edit }: { view: VisualControls; edit: (edit: VisualEdit) => void }) {
  const count = view.variants.length;
  // The frame answers a switch later. Until then the next click starts from the variant asked for.
  const asked = useRef<number | undefined>(undefined);
  useEffect(() => {
    if (view.active === asked.current) asked.current = undefined;
  }, [view.active]);
  const choose = (variant: number) => {
    asked.current = variant;
    edit({ variant });
  };
  const move = (offset: number) => choose(((asked.current ?? view.active) + offset + count) % count);
  return (
    <nav aria-label="Variant" className="col-start-2 row-start-1 flex min-w-0 items-center justify-center icon-row">
      <Button variant="ghost" size="icon" aria-label="Previous variant" onClick={() => move(-1)}>
        <ChevronIcon back className="size-(--vis-icon-action)" />
      </Button>
      <DropdownMenu
        label="Choose variant"
        className="min-w-0 shrink gap-(--layout-sm) border-0 bg-transparent p-0 emphasis-regular type-control-detail rhythm-icon text-white after:content-none sm:p-0 enabled:hover:bg-transparent enabled:hover:text-accent-ink"
        icon={<>
          <SteadyText options={view.variants} className="min-w-0">
            <span className="col-start-1 row-start-1 truncate" aria-live="polite">{view.variants[view.active]}</span>
          </SteadyText>
          <SteadyText options={[`${count} / ${count}`]} className="shrink-0 figures-table text-muted">
            <span className="col-start-1 row-start-1 text-right">{view.active + 1} / {count}</span>
          </SteadyText>
          <ChevronIcon open className="size-(--vis-icon-mark) shrink-0" />
        </>}
        items={view.variants.map((label, index) => ({ id: String(index), label, checked: index === view.active }))}
        onSelect={id => choose(Number(id))}
      />
      <Button variant="ghost" size="icon" aria-label="Next variant" onClick={() => move(1)}>
        <ChevronIcon className="size-(--vis-icon-action)" />
      </Button>
    </nav>
  );
}

function ResetButton({ reset }: { reset: () => void }) {
  return (
    <Button variant="ghost" size="icon" aria-label="Reset" title="Reset" onClick={reset}>
      <UndoIcon className="size-(--vis-icon-action)" />
    </Button>
  );
}

function ViewActions({ view, edit, expand, open, toggle }: {
  view: VisualControls;
  edit: (edit: VisualEdit) => void;
  expand?: () => void;
  open: boolean;
  toggle: () => void;
}) {
  const count = view.variants.length;
  const single = view.groups.length === 1 ? view.groups[0] : undefined;
  return (
    <div className="col-start-3 row-start-1 flex icon-row justify-end">
      {/* Only some variants have settings. Keep the place of their icons, so the arrows stay put. */}
      {open && (single ? <ResetButton reset={() => edit({ group: single.id, reset: true })} /> : count > 1 && <IconPlace />)}
      {!view.groups.length && count > 1 && <IconPlace />}
      {view.groups.length > 0 && (
        <Button variant="ghost" size="icon" className="aria-expanded:text-accent-ink"
          onClick={toggle} aria-label="Design settings" aria-expanded={open} title="Design settings">
          <ViewOptionsIcon className="size-(--vis-icon-action)" />
        </Button>
      )}
      {expand && (
        <Button variant="ghost" size="icon"
          aria-label="Expand visualization" title="Expand visualization" onClick={expand}>
          <FullScreenIcon className="size-(--vis-icon-action)" />
        </Button>
      )}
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
  if (!view.groups.length && count < 2 && !prepare && !expand) return null;
  return (
    <div role="group" aria-label="Visualization controls" className={`max-h-[45dvh] w-full shrink-0 border-t border-edge ${open ? 'overflow-auto' : 'overflow-clip'}`}>
      <div className="grid min-h-8 px-(--layout-sm) grid-cols-[1fr_minmax(0,auto)_1fr] gap-x-(--layout-icon-gap) items-center">
        <SelectionActions prepare={prepare} picking={picking} picks={picks} togglePicking={togglePicking} />
        {count > 1 && <VariantPicker view={view} edit={edit} />}
        <ViewActions view={view} edit={edit} expand={expand} open={open} toggle={() => setOpen(!open)} />
      </div>
      {open && view.groups.map(group => (
        <SettingsItemList key={group.id} className="border-t border-edge">
          {!single && (
            <div className="flex items-center justify-between pl-(--layout-md)">
              <Text variant="label" size="compact" className="min-w-0 truncate">{group.label || 'Design settings'}</Text>
              <ResetButton reset={() => edit({ group: group.id, reset: true })} />
            </div>
          )}
          {group.fields.map(field => (
            <div key={field.id} className="flex min-h-7 flex-wrap items-center justify-between gap-x-(--layout-gap) px-(--layout-md)">
              <Text variant="meta" ink="inherit" size="compact" className="min-w-0 break-words">{field.label}</Text>
              <Control field={field} change={value => edit({ group: group.id, field: field.id, value })} />
            </div>
          ))}
        </SettingsItemList>
      ))}
    </div>
  );
}
