import type { VisualPick } from '../lib/visualization-selection';
import { useEffect, useRef, useState } from 'react';
import type { VisualControls, VisualEdit, VisualField } from '../lib/visualization-settings';
import { SettingsItemList } from '../screens/settings/SettingsSection';
import { keepKeyboard } from '../lib/keyboard';
import { PreviewBarIcon } from './icons';
import { Button } from './ui/button';
import { DropdownMenu } from './ui/dropdown-menu';
import { ColorPicker } from './ui/color-picker';
import { RangeSlider } from './ui/range-slider';
import { Switch } from './ui/switch';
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
          <span className="face-app type-control-detail figures-table text-dialog-hint">{field.value}{field.unit}</span>
        </div>
      );
  }
}

/** One row of the picker. A reserve row only holds the width of its name. */
function VariantLabel({ name, count, isReserve = false }: { name: string; count: string; isReserve?: boolean }) {
  const text = isReserve ? 'truncate before:content-[attr(data-reserve)]' : 'truncate';
  return (
    <span aria-hidden={isReserve || undefined}
      className={`col-start-1 row-start-1 flex min-w-0 items-center justify-center gap-(--layout-sm) ${isReserve ? 'invisible h-0 overflow-hidden' : ''}`}>
      <span className={text} data-reserve={isReserve ? name : undefined} aria-live={isReserve ? undefined : 'polite'}>{!isReserve && name}</span>
      <span className={`shrink-0 figures-table text-muted ${isReserve ? 'before:content-[attr(data-count)]' : ''}`} data-count={count}>{!isReserve && count}</span>
      <span className="flex shrink-0 text-muted"><PreviewBarIcon name="choose" /></span>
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
            <PreviewBarIcon name="comment" />
          </Button>
          <Button variant="ghost" size="icon" className="aria-pressed:text-accent-ink"
            aria-label="Select elements" title="Select elements" aria-pressed={picking} onClick={togglePicking}>
            <PreviewBarIcon name="select" />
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
        <PreviewBarIcon name="previous" />
      </Button>
      <DropdownMenu
        label="Choose variant"
        className="min-w-0 shrink border-0 bg-transparent p-0 emphasis-regular type-control-detail rhythm-icon text-white after:content-none sm:p-0 enabled:hover:bg-transparent enabled:hover:text-accent-ink"
        icon={
          // Each name takes part in the width. The arrows stay put and the shown row is centered between them.
          <span className="grid min-w-0 grid-cols-[minmax(0,auto)]">
            {[...new Set(view.variants)].map(name => <VariantLabel key={name} name={name} count={`${count} / ${count}`} isReserve />)}
            <VariantLabel name={view.variants[view.active]} count={`${view.active + 1} / ${count}`} />
          </span>
        }
        items={view.variants.map((label, index) => ({ id: String(index), label, checked: index === view.active }))}
        onSelect={id => choose(Number(id))}
      />
      <Button variant="ghost" size="icon" aria-label="Next variant" onClick={() => move(1)}>
        <PreviewBarIcon name="next" />
      </Button>
    </nav>
  );
}

function ResetButton({ reset }: { reset: () => void }) {
  return (
    <Button variant="ghost" size="icon" aria-label="Reset" title="Reset" onClick={reset}>
      <PreviewBarIcon name="reset" />
    </Button>
  );
}

function ViewActions({ view, edit, expand, collapse, open, toggle }: {
  view: VisualControls;
  edit: (edit: VisualEdit) => void;
  expand?: () => void;
  collapse?: () => void;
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
          <PreviewBarIcon name="settings" />
        </Button>
      )}
      {expand && (
        <Button variant="ghost" size="icon" aria-label="Expand visualization" title="Expand visualization" onClick={expand}>
          <PreviewBarIcon name="expand" />
        </Button>
      )}
      {collapse && (
        <Button variant="ghost" size="icon" aria-label="Exit full screen" title="Exit full screen" onClick={collapse}>
          <PreviewBarIcon name="collapse" />
        </Button>
      )}
    </div>
  );
}

export function VisualizationControls({ view, edit, prepare, expand, collapse, picking, picks, togglePicking }: SelectionProps & {
  view: VisualControls;
  edit: (edit: VisualEdit) => void;
  expand?: () => void;
  collapse?: () => void;
}) {
  const [open, setOpen] = useState(false);
  const count = view.variants.length;
  const single = view.groups.length === 1 ? view.groups[0] : undefined;
  if (!view.groups.length && count < 2 && !prepare && !expand && !collapse) return null;
  return (
    <div role="group" aria-label="Visualization controls" className={`max-h-[45dvh] w-full shrink-0 border-t border-edge ${open ? 'overflow-auto' : 'overflow-clip'}`}>
      <div onMouseDown={keepKeyboard} className="grid min-h-8 px-(--layout-edge) grid-cols-[1fr_minmax(0,auto)_1fr] gap-x-(--layout-icon-gap) items-center">
        <SelectionActions prepare={prepare} picking={picking} picks={picks} togglePicking={togglePicking} />
        {count > 1 && <VariantPicker view={view} edit={edit} />}
        <ViewActions view={view} edit={edit} expand={expand} collapse={collapse} open={open} toggle={() => setOpen(!open)} />
      </div>
      {open && view.groups.map(group => (
        <SettingsItemList key={group.id} className="border-t border-edge px-(--layout-edge) py-(--layout-sm)">
          {!single && (
            <div className="flex min-h-8 items-center justify-between gap-x-(--layout-gap)">
              <span className="min-w-0 truncate face-app type-control-detail text-dialog-hint">{group.label || 'Design settings'}</span>
              <ResetButton reset={() => edit({ group: group.id, reset: true })} />
            </div>
          )}
          {group.fields.map(field => (
            <div key={field.id} className="flex min-h-8 flex-wrap items-center justify-between gap-x-(--layout-lg) gap-y-(--layout-xs) py-(--layout-xs)">
              <span className="min-w-0 break-words face-app type-control-detail emphasis-heading text-white">{field.label}</span>
              <Control field={field} change={value => edit({ group: group.id, field: field.id, value })} />
            </div>
          ))}
        </SettingsItemList>
      ))}
    </div>
  );
}
