import { useEditableRows } from '../use-editable-rows';
import { NestedFieldStatus } from '@/components/ui/use-field-saves';
import { SaveIndicator } from '@/components/ui/save-status';
import { SettingFeedback } from '@/components/ui/use-save-status';
import { FormLabel } from '@/components/ui/form-label';
import { SettingInfo } from '@/components/ui/setting-info';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/ui/collapsible';
import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { Select } from '@/components/ui/select';
import { Switch } from '@/components/ui/switch';
import { Text } from '@/components/ui/text';
import { createContext, useContext, useEffect, useId, useRef, useState, type ReactNode } from 'react';
import { SettingsBandsOpen } from './SettingsLayout';
import { ChevronIcon, PlusIcon, ProjectsIcon, TrashIcon } from '../../components/icons';
import { ProjectFolderSheet } from '../../components/ProjectFolderSheet';
import { PANEL_SIZES } from '@/components/ui/menu-sizes';
import { FRAMED_ROOM, framedPosition, roomBelow, type MenuPosition } from '../../lib/anchored-menu';
import type { GatewayClient } from '../../lib/gateway';
import type { SettingValue, Toggle } from '../../lib/types';
import configSchema from '../../../../../contract/schema/config.json';
import runtimePackageSchema from '../../../../../contract/schema/runtime-package.json';

// The access legend spans the editor and aligns with its add controls.
const ACCESS_DISCLOSURE_CLASS =
  'flex w-full min-w-0 items-center gap-(--layout-gap) text-left transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent motion-reduce:transition-none';

type ObjectValue = { [key: string]: SettingValue | null };
type FieldProps = {
  setting: Toggle;
  value: SettingValue;
  disabled: boolean;
  onChange: (value: SettingValue, keepRaw?: boolean) => void;
  raw?: string;
  onRawChange: (text: string, error?: string) => void;
};
const objectValue = (value: SettingValue): ObjectValue =>
  !Array.isArray(value) && typeof value === 'object' ? value : {};
const rootProperties = configSchema.$defs.filesystemRoot.properties;
const networkRuleProperties = configSchema.$defs.networkRule.properties;
type EnumSchema = { enum: string[]; 'x-vis-enum-aliases'?: Record<string, string> };
function enumValue(schema: EnumSchema, value: string): string {
  return schema['x-vis-enum-aliases']?.[value] ?? value;
}
function enumOptions(schema: EnumSchema, value: string) {
  return [...new Set([...schema.enum, value].map((option) => enumValue(schema, option)))].map(
    (value) => ({ value, label: value }),
  );
}

type NumericSchema = { type?: string; minimum?: number; maximum?: number };
function numericSchema(pointer?: string): NumericSchema {
  let node: unknown = configSchema;
  for (const key of (pointer?.split('#')[1] ?? '').split('/').slice(1)) {
    if (!node || typeof node !== 'object') return {};
    node = (node as Record<string, unknown>)[key.replace(/~1/g, '/').replace(/~0/g, '~')];
  }
  return node && typeof node === 'object' && pointer ? (node as NumericSchema) : {};
}

/** The editors whose own legend shows the setting's label and description, so the row adds none. */
export const ownsLegend = (setting: Toggle) =>
  setting.editor === 'list' || setting.editor === 'tools' || setting.editor === 'paths'
  || setting.editor === 'filesystem' || setting.editor === 'network';

/** The machine whose settings these are, so a folder field can browse its disk. */
export const SettingMachine = createContext<{ client: GatewayClient; label: string } | null>(null);

/** The state that a row shows beside its label, with the reason as the tooltip. */
export const SettingState = createContext<{ word: 'locked' | 'inherited'; reason: string } | null>(null);

/** `(locked)` or `(inherited)` beside a row label. One word replaces a sentence under the row (user). */
export function SettingTag() {
  const state = useContext(SettingState);
  const feedback = useContext(SettingFeedback);
  return <>{state && <Text variant="meta" title={state.reason}>{` (${state.word})`}</Text>}{feedback}</>;
}

const HTTP_METHODS = ['GET', 'HEAD', 'OPTIONS', 'POST', 'PUT', 'PATCH', 'DELETE'];
function methodOptions(extra: string[] = []) {
  return [...new Set([...HTTP_METHODS, ...extra.filter(Boolean)])].map((value) => ({ value, label: value }));
}

/** The last folder of a path, the default name of a root. */
function folderName(path: string): string {
  return path.replace(/\/+$/, '').split('/').pop()?.replace(/^~$/, 'home') ?? '';
}

const runtimeIdRules = runtimePackageSchema.$defs.runtime_id;
const runtimeIdPattern = new RegExp(runtimeIdRules.pattern);
const runtimeIdForbidden = new RegExp(runtimeIdRules.not.pattern);

function parseRootRuntimeSettings(text: string): ObjectValue | undefined {
  try {
    const parsed: unknown = JSON.parse(text.trim() || '{}');
    if (!parsed || typeof parsed !== 'object' || Array.isArray(parsed)) return;
    if (Object.entries(parsed).every(([id, item]) =>
      id.length <= runtimeIdRules.maxLength && runtimeIdPattern.test(id) && !runtimeIdForbidden.test(id)
      && item && typeof item === 'object' && !Array.isArray(item))) {
      return parsed as ObjectValue;
    }
  } catch {
    return;
  }
}

function RootRuntimeSettings({
  value,
  index,
  onChange,
}: {
  value: SettingValue | null | undefined;
  index: number;
  onChange: (value: SettingValue) => void;
}) {
  const [draft, setDraft] = useState<string>();
  const [error, setError] = useState(false);
  return (
    <>
      <Input
        aria-label={`Runtime settings for root ${index + 1}`}
        aria-invalid={error}
        placeholder="{}"
        value={draft ?? (value ? JSON.stringify(value) : '')}
        onChange={(event) => {
          const text = event.target.value;
          setDraft(text);
          const parsed = parseRootRuntimeSettings(text);
          setError(parsed === undefined);
          if (parsed) onChange(parsed);
        }}
        onBlur={() => {
          setDraft(undefined);
          setError(false);
        }}
      />
      {error && <span role="alert">Enter a JSON object with one settings object per runtime ID.</span>}
    </>
  );
}

function FieldStatus({ path, label }: { path: string; label: string }) {
  const status = useContext(NestedFieldStatus);
  return <SaveIndicator label={label} status={status(path)} />;
}

function ListHeader({
  label,
  hint,
  onAdd,
  children,
}: {
  label: string;
  /** One sentence under the legend, beside the add action. */
  hint?: string;
  /** Gets the pressed button, so a panel that it opens can hang from it. */
  onAdd: (anchor: HTMLElement) => void;
  children: ReactNode;
}) {
  return (
    <legend className="flex w-full items-center justify-between gap-(--layout-gap)">
      <span className="flex min-w-0 items-center">
        <Text variant="label" className="truncate">{children}</Text>
        <SettingInfo label={label} hint={hint} />
      </span>
      <Button size="icon" variant="ghost" aria-label={label} title={label} onClick={(event) => onAdd(event.currentTarget)}>
        <PlusIcon className="size-4" />
      </Button>
    </legend>
  );
}

/**
 * An access editor: its legend is named like every other setting row, and its own lists
 * stand one step in, as the rows under a parent setting do. The uppercase group type
 * belongs to subsection bands only. The lists start folded under the legend (user), and a
 * search opens them, so a folded editor cannot hide a match.
 */
function AccessGroup({ setting, children }: { setting: Toggle; children: ReactNode }) {
  const [isOpen, setOpen] = useState(useContext(SettingsBandsOpen));
  const bodyId = useId();
  return (
    <fieldset className="min-w-0">
      <legend className="flex w-full items-center">
        <Button
          variant="plain"
          nativeClick
          className={ACCESS_DISCLOSURE_CLASS}
          aria-expanded={isOpen}
          aria-controls={isOpen ? bodyId : undefined}
          onClick={() => setOpen((open) => !open)}
        >
          <span className="min-w-0 flex-1">
            <Text variant="label" ink="inherit" className="block">
              {setting.label}<SettingTag />
            </Text>
          </span>
          {/* The chevron stands on the trailing rail of the add marks under it. */}
          <span className="flex size-8 shrink-0 items-center justify-center mouse:size-7">
            <ChevronIcon open={isOpen} className="size-3.5 text-dialog-hint" />
          </span>
        </Button>
        <SettingInfo label={setting.label} hint={setting.description} />
      </legend>
      <CollapsibleContent open={isOpen} id={bodyId} className="settings-expanded space-y-(--layout-md) ps-(--layout-md) sm:ps-(--layout-lg)">
        {children}
      </CollapsibleContent>
    </fieldset>
  );
}

/** The row count at the first render, lowered by each removal: a row at or past it was added here. */
function useFirstCount(count: number) {
  const [first, setFirst] = useState(count);
  if (count < first) setFirst(count);
  return Math.min(first, count);
}

/**
 * One card of a repeated editor. It starts folded to one row that names it, with an
 * `n / total` count on the right when there are several; a card that the person adds starts open.
 */
function Entry({ index, count, name, detail, isAdded, children }: {
  index: number;
  count: number;
  /** What the folded row names in bold, such as the folder. */
  name: string;
  /** What the folded row adds in italic, such as the access. */
  detail: string;
  isAdded: boolean;
  children: ReactNode;
}) {
  const [isOpen, setOpen] = useState(isAdded);
  const bodyId = useId();
  return (
    <div className="overflow-hidden">
      <CollapsibleTrigger
        open={isOpen}
        aria-controls={isOpen ? bodyId : undefined}
        size="lg"
        className="px-(--layout-gutter)"
        onClick={() => setOpen((open) => !open)}
      >
        <span className="min-w-0 truncate emphasis-strong">{name}</span>{' '}
        <span className="shrink-0 slant-aside">({detail})</span>
        {count > 1 && ' '}
        {count > 1 && <span className="ms-auto shrink-0 figures-table">{index + 1} / {count}</span>}
      </CollapsibleTrigger>
      <CollapsibleContent open={isOpen} id={bodyId} className="settings-expanded space-y-(--layout-sm) px-(--layout-gutter) pb-(--layout-md)">
        {children}
      </CollapsibleContent>
    </div>
  );
}

function StringList({
  path,
  label,
  name = label,
  hint,
  value,
  onChange,
  disabled,
  numbers = false,
  suggestions,
  tag,
}: {
  path?: string;
  /** The visible legend. */
  label: string;
  /** The row state beside the legend, only where the legend names the setting. */
  tag?: ReactNode;
  /** One sentence on what the list does. */
  hint?: string;
  /** The accessible prefix; it keeps nested control names unique. */
  name?: string;
  value: SettingValue | null | undefined;
  onChange: (value: SettingValue[]) => void;
  disabled: boolean;
  numbers?: boolean;
  /** Values that each entry offers for completion. */
  suggestions?: string[];
}) {
  const rows = Array.isArray(value) ? value : [];
  const entries = useEditableRows(rows);
  const suggestionsId = useId();
  return (
    <fieldset disabled={disabled} className="min-w-0 space-y-(--layout-sm)">
      <ListHeader label={`Add ${name.toLowerCase()}`} hint={hint} onAdd={() => onChange([...rows, numbers ? 0 : ''])}>
        {label}{tag}{path && <FieldStatus path={path} label={label} />}
        {/* Hidden, so it goes in the legend: a sibling would keep the spacing margin under the legend. */}
        {!!suggestions?.length && (
          <datalist id={suggestionsId}>
            {suggestions.map((suggestion) => (
              <option key={suggestion} value={suggestion} />
            ))}
          </datalist>
        )}
      </ListHeader>
      {rows.map((entry, index) => (
        <div key={entries.keys[index]} className="flex min-w-0 items-center gap-(--layout-gap)">
          <Input
            className="min-w-0 flex-1"
            aria-label={`${name} ${index + 1}`}
            type={numbers ? 'number' : 'text'}
            list={suggestions?.length ? suggestionsId : undefined}
            value={String(entry)}
            onChange={(event) =>
              onChange(
                rows.map((row, i) =>
                  i === index ? (numbers ? Number(event.target.value) : event.target.value) : row,
                ),
              )
            }
          />
          <Button
            size="icon"
            aria-label={`Remove ${name} ${index + 1}`}
            variant="remove"
            onClick={() => onChange(entries.remove(index))}
          >
            <TrashIcon className="size-3.5" />
          </Button>
        </div>
      ))}
    </fieldset>
  );
}
const ROOT_ACCESS: Record<string, string> = { 'read-write': 'Read and write', 'read-only': 'Read only' };
const RULE_ACCESS_HINT: Record<string, string> = {
  'read-only': 'Only GET, HEAD and OPTIONS requests.',
  'read-write': 'Every HTTP method.',
  none: 'No requests to this host.',
};
const RULE_ACCESS: Record<string, string> = {
  'read-only': 'Read only',
  'read-write': 'All methods',
  none: 'Blocked',
};
function labelled(options: { value: string; label: string }[], labels: Record<string, string>) {
  return options.map((option) => ({ ...option, label: labels[option.value] ?? option.label }));
}

/** A field in a card, with the card's trash on the same row when it is the first field. */
function CardField({
  path,
  label,
  hint,
  onRemove,
  removeLabel,
  children,
}: {
  label: string;
  hint?: string;
  onRemove?: () => void;
  removeLabel?: string;
  path: string;
  children: ReactNode;
}) {
  const status = useContext(NestedFieldStatus);
  const field = (
    <FormLabel label={label} hint={hint} status={status(path)}>
      {children}
    </FormLabel>
  );
  if (!onRemove) return field;
  return (
    <div className="flex min-w-0 items-end gap-(--layout-gap)">
      <div className="min-w-0 flex-1">{field}</div>
      <span className="flex shrink-0">
        <Button size="icon" aria-label={removeLabel ?? 'Remove'} variant="remove" onClick={onRemove}>
          <TrashIcon className="size-3.5" />
        </Button>
      </span>
    </div>
  );
}

/** A switch on the right with its name and effect on the left. */
function ToggleRow({
  path,
  label,
  hint,
  name,
  isOn,
  disabled,
  density = 'compact',
  onClick,
}: {
  label: string;
  hint: string;
  path: string;
  /** The accessible name; it keeps the switch unique among cards. */
  name: string;
  isOn: boolean;
  disabled?: boolean;
  /** `compact` in a card; a row of its own uses the switch of every other settings row. */
  density?: 'default' | 'compact';
  onClick: () => void;
}) {
  return (
    <div className="flex min-w-0 items-center gap-(--layout-md)">
      <div className="flex min-w-0 flex-1 items-center">
        <Text variant="label">{label}</Text>
        <FieldStatus path={path} label={name} />
        <SettingInfo label={name} hint={hint} />
      </div>
      <Switch size={density === 'compact' ? 'sm' : 'default'} label={name} checked={isOn} disabled={disabled} onCheckedChange={onClick} />
    </div>
  );
}

function RootsEditor({ setting, value, disabled, onChange }: FieldProps) {
  const machine = useContext(SettingMachine);
  // The root that the folder sheet fills (an index, or `'new'`), the button and the place.
  const [picking, setPicking] = useState<
    { target: number | 'new'; anchor: HTMLElement; at: MenuPosition } | null
  >(null);
  // The sheet drops from the pressed button but keeps to this field's column.
  const frame = useRef<HTMLFieldSetElement>(null);
  const place = (anchor: HTMLElement) =>
    framedPosition(
      anchor.getBoundingClientRect(),
      frame.current?.getBoundingClientRect() ?? { left: 0, width: PANEL_SIZES.browse.width },
    );
  const pick = (target: number | 'new', anchor: HTMLElement) => {
    // Bring a button near the foot of the screen up, so the sheet opens below it.
    if (roomBelow(anchor.getBoundingClientRect()) < FRAMED_ROOM) {
      anchor.scrollIntoView({ block: 'center', behavior: 'instant' });
    }
    setPicking({ target, anchor, at: place(anchor) });
  };
  // The sheet stays under its button when the page scrolls or the window changes size.
  const pickedAnchor = picking?.anchor;
  useEffect(() => {
    if (!pickedAnchor) return;
    const follow = () => setPicking((held) => held && { ...held, at: place(held.anchor) });
    window.addEventListener('resize', follow);
    document.addEventListener('scroll', follow, true);
    return () => {
      window.removeEventListener('resize', follow);
      document.removeEventListener('scroll', follow, true);
    };
  }, [pickedAnchor]);
  const rows = Array.isArray(value) ? value : [];
  const entries = useEditableRows(rows);
  const first = useFirstCount(rows.length);
  const update = (index: number, key: string, next: SettingValue) =>
    onChange(rows.map((row, i) => {
      if (i !== index) return row;
      const updated = { ...objectValue(row), [key]: next };
      if ((key === 'description' && next === '')
        || (key === 'runtime_settings' && Object.keys(objectValue(next)).length === 0)) delete updated[key];
      return updated;
    }));
  // The name follows the folder until someone types a different one.
  const setPath = (index: number, path: string) =>
    onChange(rows.map((row, i) => {
      if (i !== index) return row;
      const old = objectValue(row);
      const id = String(old.id ?? '');
      const isNameDerived = !id || id === folderName(String(old.path ?? ''));
      return { ...old, path, ...(isNameDerived ? { id: folderName(path) } : {}) };
    }));
  const choose = (path: string) => {
    if (picking?.target === 'new') onChange([...rows, { id: folderName(path), path, access: 'read-write' }]);
    else if (picking) setPath(picking.target, path);
    setPicking(null);
  };
  return (
    <fieldset ref={frame} disabled={disabled} className="min-w-0 space-y-(--layout-md)">
      <ListHeader
        label="Add filesystem root"
        hint={setting.description}
        onAdd={(anchor) =>
          machine ? pick('new', anchor) : onChange([...rows, { id: '', path: '', access: 'read-write' }])
        }
      >
        {setting.label}<SettingTag />
      </ListHeader>
      {rows.map((entry, index) => {
        const row = objectValue(entry);
        const access = String(row.access ?? 'read-write');
        const path = String(row.path ?? '');
        return (
          <Entry
            key={entries.keys[index]}
            index={index}
            count={rows.length}
            name={path || 'New folder'}
            detail={ROOT_ACCESS[enumValue(rootProperties.access, access)] ?? access}
            isAdded={index >= first}
          >
            <CardField
              path={`${index}.path`} label="Folder"
              removeLabel={`Remove root ${index + 1}`}
              onRemove={() => onChange(entries.remove(index))}
            >
              <span className="flex min-w-0 items-center gap-(--layout-gap)">
                <Input
                  className="min-w-0 flex-1"
                  aria-label={`Root path ${index + 1}`}
                  placeholder="~/docs"
                  value={path}
                  onChange={(event) => setPath(index, event.target.value)}
                />
                {machine && (
                  <Button
                    size="icon"
                    variant="outline"
                    aria-label={`Choose folder for root ${index + 1}`}
                    title="Choose folder"
                    onClick={(event) => pick(index, event.currentTarget)}
                  >
                    <ProjectsIcon className="size-4" />
                  </Button>
                )}
              </span>
            </CardField>
            <CardField path={`${index}.id`} label="Name" hint="Filled in from the folder. Change it only if two roots share a name.">
              <Input
                aria-label={`Root name ${index + 1}`}
                placeholder={folderName(path) || 'docs'}
                value={String(row.id ?? '')}
                onChange={(event) => update(index, 'id', event.target.value)}
              />
            </CardField>
            <CardField path={`${index}.access`} label="Access">
              <Select
                aria-label={`Root access ${index + 1}`}
                className="w-full"
                value={enumValue(rootProperties.access, access)}
                options={labelled(enumOptions(rootProperties.access, access), ROOT_ACCESS)}
                onValueChange={(next) => update(index, 'access', next)}
              />
            </CardField>
            <CardField path={`${index}.description`} label="Description" hint="Optional. Tells the agent what the folder holds.">
              <Input
                aria-label={`Root description ${index + 1}`}
                placeholder="Project notes"
                value={String(row.description ?? '')}
                onChange={(event) => update(index, 'description', event.target.value)}
              />
            </CardField>
            <CardField path={`${index}.runtime_settings`} label="Runtime settings" hint={rootProperties.runtime_settings.description}>
              <RootRuntimeSettings
                value={row.runtime_settings}
                index={index}
                onChange={(next) => update(index, 'runtime_settings', next)}
              />
            </CardField>
            <ToggleRow
              path={`${index}.search`} label="Include in search"
              hint="A search without a folder also looks here."
              name={`Search root ${index + 1}`}
              isOn={row.search !== false}
              onClick={() => update(index, 'search', row.search === false)}
            />
            <ToggleRow
              path={`${index}.optional`} label="Skip when missing"
              hint="A machine without this folder ignores it, with no error."
              name={`Optional root ${index + 1}`}
              isOn={row.optional === true}
              onClick={() => update(index, 'optional', row.optional !== true)}
            />
          </Entry>
        );
      })}
      {machine && picking && (
        <ProjectFolderSheet
          label={machine.label}
          mode="pick"
          at={picking.at}
          client={machine.client}
          startAt={picking.target === 'new' ? null : String(objectValue(rows[picking.target]).path ?? '') || null}
          knownRoots={new Set()}
          onCancel={() => setPicking(null)}
          onChoose={choose}
        />
      )}
    </fieldset>
  );
}

function RequestRules({
  rule,
  value,
  onChange,
  disabled,
}: {
  /** One-based host rule number; it keeps each request control name unique. */
  rule: number;
  value: SettingValue | null | undefined;
  onChange: (value: SettingValue[]) => void;
  disabled: boolean;
}) {
  const rows = Array.isArray(value) ? value : [];
  const entries = useEditableRows(rows);
  const update = (index: number, key: string, text: string) =>
    onChange(
      rows.map((entry, i) => {
        if (i !== index) return entry;
        const next = { ...objectValue(entry), [key]: text };
        if (key === 'path' && !text) delete next.path;
        return next;
      }),
    );
  return (
    <fieldset disabled={disabled} className="min-w-0 space-y-(--layout-sm)">
      <ListHeader label={`Add allowed request to rule ${rule}`}
        hint="Requests allowed beyond the access level, for example POST to /v1/issues/**."
        onAdd={() => onChange([...rows, { method: 'GET' }])}>
        Allowed requests<FieldStatus path={`rules.${rule - 1}.allow`} label="Allowed requests" />
      </ListHeader>
      {rows.map((entry, index) => {
        const row = objectValue(entry);
        return (
          <div key={entries.keys[index]} className="flex min-w-0 items-center gap-(--layout-gap)">
            <div className="w-28 shrink-0">
              <Select
                aria-label={`Rule ${rule} request ${index + 1} method`}
                className="w-full"
                value={String(row.method ?? 'GET')}
                options={methodOptions([String(row.method ?? '')])}
                onValueChange={(next) => update(index, 'method', next)}
              />
            </div>
            <Input
              className="min-w-0 flex-1"
              aria-label={`Rule ${rule} request ${index + 1} path`}
              placeholder="Any path, or /v1/issues/**"
              value={String(row.path ?? '')}
              onChange={(event) => update(index, 'path', event.target.value)}
            />
            <Button
              size="icon"
              aria-label={`Remove rule ${rule} request ${index + 1}`}
              variant="remove"
              onClick={() => onChange(entries.remove(index))}
            >
              <TrashIcon className="size-3.5" />
            </Button>
          </div>
        );
      })}
    </fieldset>
  );
}

function NetworkRules({
  value,
  onChange,
  disabled,
}: {
  value: SettingValue | null | undefined;
  onChange: (value: SettingValue[]) => void;
  disabled: boolean;
}) {
  const rows = Array.isArray(value) ? value : [];
  const entries = useEditableRows(rows);
  const first = useFirstCount(rows.length);
  const update = (index: number, key: string, next: SettingValue) =>
    onChange(
      rows.map((entry, i) => (i === index ? { ...objectValue(entry), [key]: next } : entry)),
    );
  return (
    <fieldset disabled={disabled} className="space-y-(--layout-md)">
      <ListHeader label="Add host rule" onAdd={() => onChange([...rows, { host: '', access: 'read-only' }])}>
        Host rules
      </ListHeader>
      {rows.map((entry, index) => {
        const row = objectValue(entry);
        const ruleAccess = enumValue(networkRuleProperties.access, String(row.access ?? 'read-write'));
        return (
          <Entry
            key={entries.keys[index]}
            index={index}
            count={rows.length}
            name={String(row.host ?? '') || 'New host'}
            detail={RULE_ACCESS[ruleAccess] ?? ruleAccess}
            isAdded={index >= first}
          >
            <CardField
              path={`rules.${index}.host`} label="Host"
              removeLabel={`Remove host rule ${index + 1}`}
              onRemove={() => onChange(entries.remove(index))}
            >
              <Input
                aria-label={`Rule host ${index + 1}`}
                placeholder="api.example.com"
                value={String(row.host ?? '')}
                onChange={(event) => update(index, 'host', event.target.value)}
              />
            </CardField>
            <CardField path={`rules.${index}.access`} label="Access" hint={RULE_ACCESS_HINT[ruleAccess]}>
              <Select
                aria-label={`Rule access ${index + 1}`}
                className="w-full"
                value={ruleAccess}
                options={labelled(
                  enumOptions(networkRuleProperties.access, String(row.access ?? 'read-write')),
                  RULE_ACCESS,
                )}
                onValueChange={(next) => update(index, 'access', next)}
              />
            </CardField>
            <CardField path={`rules.${index}.methods`} label="Methods" hint="Optional. Pick methods to replace the access level.">
              <Select
                aria-label={`Rule ${index + 1} methods`}
                className="w-full"
                value={Array.isArray(row.methods) ? row.methods.map(String) : []}
                noneLabel="As the access allows"
                options={methodOptions(Array.isArray(row.methods) ? row.methods.map(String) : [])}
                onValueChange={(next) => update(index, 'methods', next)}
              />
            </CardField>
            <StringList
              path={`rules.${index}.ports`} label="Ports"
              hint="Optional. Only these ports, for example 443."
              name={`Rule ${index + 1} ports`}
              numbers
              value={row.ports}
              disabled={disabled}
              onChange={(next) => update(index, 'ports', next)}
            />
            <RequestRules
              rule={index + 1}
              value={row.allow}
              disabled={disabled}
              onChange={(next) => update(index, 'allow', next)}
            />
          </Entry>
        );
      })}
    </fieldset>
  );
}

/**
 * The editor for a number, list or object setting. Switches, choices and text
 * keep their own rows in `MachineSettings`.
 */
export function SettingField(props: FieldProps) {
  const { setting, value, onChange, disabled } = props;
  if (setting.type === 'number') {
    const schema = numericSchema(setting.schema);
    return (
      <Input
        type="number"
        aria-label={setting.label}
        disabled={disabled}
        min={schema.minimum}
        max={schema.maximum}
        step={schema.type === 'integer' ? 1 : 'any'}
        value={props.raw ?? String(value)}
        onChange={(event) => {
          const { value, valueAsNumber } = event.currentTarget;
          const parsed = Number.isFinite(valueAsNumber);
          props.onRawChange(value, parsed ? undefined : 'Enter a number.');
          if (parsed) onChange(valueAsNumber, true);
        }}
      />
    );
  }
  if (setting.editor === 'paths') return <RootsEditor {...props} />;
  if (setting.editor === 'filesystem') {
    const object = objectValue(value);
    return (
      <AccessGroup setting={setting}>
        {[
          ['allow', 'Allowed paths', 'Filesystem roots or folders that sandboxed commands can use.'],
          ['deny_read', 'Blocked read paths', 'No command can read these, for example **/.env*.'],
          ['deny_write', 'Blocked write paths', 'No command can change these.'],
        ].map(([key, label, hint]) => (
          <StringList
            key={key}
            path={key}
            label={label}
            hint={hint}
            value={object[key]}
            disabled={disabled}
            onChange={(next) => onChange({ ...object, [key]: next })}
          />
        ))}
      </AccessGroup>
    );
  }
  if (setting.editor === 'network') {
    const object = objectValue(value);
    return (
      <AccessGroup setting={setting}>
        {[
          ['allowed_domains', 'Allowed domains', 'Hosts that commands can reach. *.pypi.org also works.'],
          ['denied_domains', 'Blocked domains', 'Blocked even when another list allows them.'],
          ['exclude_domains', 'Excluded domains', 'No HTTPS inspection, for clients that pin certificates.'],
        ].map(([key, label, hint]) => (
          <StringList
            key={key}
            path={key}
            label={label}
            hint={hint}
            value={object[key]}
            disabled={disabled}
            onChange={(next) => onChange({ ...object, [key]: next })}
          />
        ))}
        <ToggleRow
          path="allow_private" label="Private network access"
          hint="Commands can reach private addresses, such as 10.0.0.5."
          name="Private network access"
          density="default"
          isOn={object.allow_private === true}
          disabled={disabled}
          onClick={() => onChange({ ...object, allow_private: object.allow_private !== true })}
        />
        <StringList
          path="inbound_ports" label="Inbound ports"
          hint="Ports where a server in the sandbox accepts connections."
          value={object.inbound_ports}
          numbers
          disabled={disabled}
          onChange={(next) => onChange({ ...object, inbound_ports: next })}
        />
        <NetworkRules
          value={object.rules}
          disabled={disabled}
          onChange={(next) => onChange({ ...object, rules: next })}
        />
      </AccessGroup>
    );
  }
  if (setting.editor === 'list' || setting.editor === 'tools')
    return (
      <StringList
        label={setting.label}
        tag={<SettingTag />}
        hint={setting.description}
        value={value}
        disabled={disabled}
        onChange={onChange}
        suggestions={setting.editor === 'tools' ? setting.suggestions : undefined}
      />
    );
  return (
    <Text as="p" variant="description">
      Edit this setting in your configuration file.
    </Text>
  );
}
