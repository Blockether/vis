import { useState, type ReactNode } from 'react';
import { ArrowOutIcon, CloseIcon, ImageIcon, PlusIcon, SaveIcon, ThinkingLevelIcon, TrashIcon, UndoIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import { iconSize } from '@/lib/ui/classes';
import { ColorPicker } from '@/components/ColorPicker/ColorPicker';
import { CopyButton } from '@/components/CopyButton/CopyButton';
import { FormLabel } from '@/components/FormLabel/FormLabel';
import { Input } from '@/components/Input/Input';
import { LevelSlider } from '@/components/LevelSlider/LevelSlider';
import { RadioGroup } from '@/components/RadioGroup/RadioGroup';
import { RangeSlider } from '@/components/RangeSlider/RangeSlider';
import { SearchInput, SearchTrigger } from '@/components/SearchInput/SearchInput';
import { Select } from '@/components/Select/Select';
import { Switch } from '@/components/Switch/Switch';
import { Textarea } from '@/components/Textarea/Textarea';
import { Toggle } from '@/components/Toggle/Toggle';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { Example, Row } from './Example';

const saveStates = ['idle', 'dirty', 'saving', 'saved', 'error'] as const;
const levels = ['low', 'medium', 'high', 'max'] as const;
const levelHints = new Map<string, string>([['low', 'Fast'], ['medium', 'Balanced'], ['high', 'Thorough'], ['max', 'Hard problems']]);
const options = [
  { value: 'local', label: 'Local' },
  { value: 'remote', label: 'Remote' },
  { value: 'shared', label: 'Shared' },
];
function Field({ label, children }: { label: string; children: ReactNode }) {
  return <Row label={label}><div className="grid w-full min-w-0 max-w-sm">{children}</div></Row>;
}

const buttonSamples = [
  { variant: 'default', label: 'Save', Icon: SaveIcon },
  { variant: 'outline', label: 'Copy ID' },
  { variant: 'cancel', label: 'Cancel', Icon: UndoIcon },
  { variant: 'ghost', label: 'Skip', Icon: ArrowOutIcon },
  { variant: 'danger', label: 'Delete', Icon: TrashIcon },
  { variant: 'info', label: 'Image #1', Icon: ImageIcon },
] as const;

function ButtonRow(sample: typeof buttonSamples[number]) {
  const { variant, label } = sample;
  const [left, setLeft] = useState(variant === 'outline' || variant === 'info');
  const [right, setRight] = useState(variant === 'cancel' || variant === 'info');
  const [removed, setRemoved] = useState(false);
  const close = right ? <CloseIcon className={iconSize.mark} /> : undefined;
  return (
    <div data-button-example className="grid w-full grid-cols-[min(8rem,38%)_minmax(0,1fr)] items-center gap-x-(--layout-lg) gap-y-(--layout-sm) @md/preview:grid-cols-[8rem_12rem_auto]">
      <span data-variant-label className="type-ui emphasis-strong">{variant}</span>
      <div data-sample className="flex items-center">
        {variant === 'outline' ? (
          <CopyButton value="session-42" label="Copy session ID" showIcon={left} trailingIcon={close}>{label}</CopyButton>
        ) : (
          <Button type="button" variant={variant}
            leadingIcon={left ? <sample.Icon className={iconSize.mark} /> : undefined}
            trailingIcon={close}
            trailingAction={variant === 'info' && right && !removed
              ? { 'aria-label': 'Remove image', onClick: () => setRemoved(true) } : undefined}
            onClick={removed ? () => setRemoved(false) : undefined}>
            {removed ? 'Restore' : label}
          </Button>
        )}
      </div>
      <div className="col-start-2 flex items-center gap-(--layout-lg) @md/preview:col-start-3">
        <Checkbox variant="bare" aria-label={variant + ' left icon'} checked={left} onCheckedChange={setLeft}>Left</Checkbox>
        <Checkbox variant="bare" aria-label={variant + ' right icon'} checked={right} onCheckedChange={setRight}>Right</Checkbox>
      </div>
    </div>
  );
}

function Buttons() {
  return (
    <Example id="button" title="Button" files={['Button', 'CopyButton']} summary="Toggle the left and right icons independently.">
      {buttonSamples.map(sample => <ButtonRow key={sample.variant} {...sample} />)}
    </Example>
  );
}

function Inputs() {
  const [name, setName] = useState('Workspace');
  return (
    <Example id="input" title="Input" summary="Single-line fields." files={['Input']}>
      <Field label="Default"><Input aria-label="Name" placeholder="Name" /></Field>
      <Field label="With action">
        <Input aria-label="Project name" placeholder="Project name" value={name} onChange={event => setName(event.target.value)}
          actionOutside action={<Button type="button" className="h-(--layout-control-height)" disabled={!name} onClick={() => setName('')}>Clear</Button>} />
      </Field>
      <Field label="Password"><Input aria-label="Password" type="password" autoComplete="off" defaultValue="example" /></Field>
    </Example>
  );
}

function Textareas() {
  return (
    <Example id="textarea" title="Textarea" summary="Grows as you type." files={['Textarea']}>
      <div className="w-full max-w-sm">
        <Textarea aria-label="Note" autoGrow placeholder="Write a note" />
      </div>
    </Example>
  );
}

function Searches() {
  const [query, setQuery] = useState('gateway');
  const [settings, setSettings] = useState('');
  const [open, setOpen] = useState(false);
  const field = { value: query, onClear: () => setQuery(''), onChange: (event: { target: { value: string } }) => setQuery(event.target.value) };
  return (
    <Example id="search-input" title="Search input" summary="Add a path, actions or a shortcut. Escape clears the settings query." files={['SearchInput']}>
      <Field label="default"><SearchInput {...field} aria-label="Search" placeholder="Search" /></Field>
      <Field label="path and action">
        <SearchInput {...field} aria-label="Search files" placeholder="Search files"
          breadcrumbs={<span className="shrink-0 face-app type-ui">src /</span>}
          actions={<Button variant="ghost" size="icon" aria-label="Add" title="Add" onClick={() => setQuery('new')}><PlusIcon /></Button>} />
      </Field>
      <Field label="settings">
        <div className="settings-view grid min-w-0">
          <SearchInput shortcut="/" aria-label="Search settings" placeholder="Search settings"
            clearLabel="Clear settings search" clearOnEscape value={settings} onChange={event => setSettings(event.target.value)} onClear={() => setSettings('')} />
        </div>
      </Field>
      <Field label="trigger">
        {open
          ? <SearchInput {...field} aria-label="Search sessions" placeholder="Search sessions" onCloseSearch={() => setOpen(false)} />
          : <SearchTrigger label="Open search" onPress={() => setOpen(true)} />}
      </Field>
      <Field label="disabled"><SearchTrigger label="Search unavailable" onPress={null} /></Field>
    </Example>
  );
}

const checkboxChoices = ['row', 'bare', 'icon'].map(id => ({ id, label: id }));

function Checkboxes() {
  const [selected, setSelected] = useState('row');
  const [checked, setChecked] = useState(true);
  const [mixed, setMixed] = useState<boolean | 'indeterminate'>('indeterminate');
  return (
    <Example id="checkbox" title="Checkbox" summary="An independent choice, with a mixed state." files={['Checkbox']}
      variants={{ choices: checkboxChoices, selected, onSelect: setSelected }}>
      {selected === 'row' && <div className="grid w-full max-w-sm">
        <Checkbox checked={checked} onCheckedChange={setChecked}>Notifications</Checkbox>
        <Checkbox checked={mixed} onCheckedChange={setMixed}>All channels</Checkbox>
        <Checkbox checked={false} disabled>Disabled</Checkbox>
      </div>}
      {selected === 'bare' && <>
        <Checkbox variant="bare" checked={checked} onCheckedChange={setChecked}>Notifications</Checkbox>
        <Checkbox variant="bare" checked disabled>Disabled</Checkbox>
      </>}
      {selected === 'icon' && <>
        <Checkbox variant="icon" aria-label="Notifications" checked={checked} onCheckedChange={setChecked} />
        <Checkbox variant="icon" aria-label="Unavailable" disabled checked={false} />
        <Checkbox variant="icon" aria-label="Required" disabled checked />
      </>}
    </Example>
  );
}

function RadioGroups() {
  const [one, setOne] = useState<string | string[]>('local');
  const [many, setMany] = useState<string | string[]>(['local', 'shared']);
  return (
    <Example id="radio-group" title="Radio group" summary="One choice or several from a short list." files={['RadioGroup']}>
      <Field label="Single"><RadioGroup id="design-radio-one" label="Single" options={options} value={one} disabled={false} onChange={setOne} /></Field>
      <Field label="Multiple"><RadioGroup id="design-radio-many" label="Multiple" options={options} value={many} disabled={false} onChange={setMany} /></Field>
      <Field label="Disabled"><RadioGroup id="design-radio-off" label="Disabled" options={options} value="remote" disabled onChange={setOne} /></Field>
    </Example>
  );
}

function Toggles() {
  const [pressed, setPressed] = useState(false);
  return (
    <Example id="toggle" title="Toggle" summary="A button that stays pressed." files={['Toggle']}>
      <Row label="outline">
        <Toggle pressed={pressed} onPressedChange={setPressed}>Pin</Toggle>
        <Toggle defaultPressed>Follow</Toggle>
      </Row>
      <Row label="disabled">
        <Toggle disabled>Pin</Toggle>
        <Toggle pressed disabled>Follow</Toggle>
      </Row>
    </Example>
  );
}

function ToggleGroups() {
  const [value, setValue] = useState('local');
  return (
    <Example id="toggle-group" title="Toggle group" summary="Pick one location. Arrow keys skip unavailable options." files={['ToggleGroup']}>
      <Row label="picker">
        <ToggleGroup type="single" variant="picker" aria-label="Location" value={value} onValueChange={setValue}>
          {options.map(({ value, label }) => (
            <ToggleGroupItem key={value} value={value} disabled={value === 'remote'}>{label}</ToggleGroupItem>
          ))}
        </ToggleGroup>
      </Row>
    </Example>
  );
}

function Switches() {
  const [checked, setChecked] = useState(true);
  return (
    <Example id="switch" title="Switch" summary="Turns a setting on or off at once." files={['Switch']}>
      <Row label="default"><Switch label="Default" checked={checked} onCheckedChange={setChecked} /></Row>
      <Row label="sm"><Switch label="Small" size="sm" checked={checked} onCheckedChange={setChecked} /></Row>
      <Row label="busy"><Switch label="Busy" isBusy checked={checked} onCheckedChange={setChecked} /></Row>
      <Row label="disabled">
        <Switch label="Disabled off" disabled checked={false} />
        <Switch label="Disabled on" disabled checked />
      </Row>
    </Example>
  );
}

const rangeChoices = [
  { id: 'horizontal', label: 'Horizontal' },
  { id: 'vertical', label: 'Vertical' },
  { id: 'disabled', label: 'Disabled' },
];
const levelChoices = [
  { id: 'hint', label: 'With icon' },
  { id: 'plain', label: 'Plain' },
  { id: 'fixed', label: 'Fixed' },
];
function RangeSliders() {
  const [value, setValue] = useState(40);
  const [selected, setSelected] = useState(rangeChoices[0].id);
  const vertical = selected === 'vertical';
  return (
    <Example id="range-slider" title="Range slider" summary="Change the track without losing the current value." files={['RangeSlider']}
      variants={{ choices: rangeChoices, selected, onSelect: setSelected }}>
      <RangeSlider aria-label="Value" aria-orientation={vertical ? 'vertical' : 'horizontal'}
        className={vertical ? 'h-28 w-11' : 'min-w-0 max-w-sm flex-1'} disabled={selected === 'disabled'}
        min={0} max={100} value={value} onChange={event => setValue(event.target.valueAsNumber)} />
      <output className="w-8 shrink-0 text-right emphasis-strong">{value}</output>
    </Example>
  );
}

function LevelSliders() {
  const [level, setLevel] = useState('medium');
  const [selected, setSelected] = useState(levelChoices[0].id);
  return (
    <Example id="level-slider" title="Level slider" summary="Choose a level. Wider tracks also show a hint." files={['LevelSlider']}
      variants={{ choices: levelChoices, selected, onSelect: setSelected }}>
      <div className="w-full min-w-0 max-w-sm">
        {selected === 'fixed' ? <LevelSlider label="Fixed effort" levels={['standard']} value="standard" onPick={() => {}} /> :
          <LevelSlider label={selected === 'hint' ? 'Thinking' : 'Effort'} levels={levels} value={level} onPick={setLevel}
            icon={selected === 'hint' ? <ThinkingLevelIcon className={iconSize.row} /> : undefined}
            hint={selected === 'hint' ? next => levelHints.get(next) : undefined} />}
      </div>
    </Example>
  );
}

function Selects() {
  const [value, setValue] = useState('local');
  const [empty, setEmpty] = useState('');
  const [values, setValues] = useState(['local']);
  return (
    <Example id="select" title="Select" summary="One choice or a filter in an anchored list." files={['Select']}>
      <Field label="Single"><Select aria-label="Single" className="w-full" options={options} value={value} onValueChange={setValue} /></Field>
      <Field label="Placeholder"><Select aria-label="Placeholder" className="w-full" placeholder="Choose a place" options={options} value={empty} onValueChange={setEmpty} /></Field>
      <Field label="Multiple"><Select aria-label="Multiple" className="w-full" noneLabel="All places" options={options} value={values} onValueChange={setValues} /></Field>
      <Field label="Disabled option">
        <Select aria-label="Disabled option" className="w-full" options={options.map((option) => ({ ...option, disabled: option.value === 'remote' }))} value={value} onValueChange={setValue} />
      </Field>
      <Field label="Disabled"><Select aria-label="Disabled" className="w-full" disabled options={options} value={value} onValueChange={setValue} /></Field>
      <Field label="No options"><Select aria-label="No options" className="w-full" options={[]} value="" onValueChange={setEmpty} /></Field>
    </Example>
  );
}

function ColorPickers() {
  const palette = getComputedStyle(document.documentElement);
  const pens = ['err', 'primary', 'ok', 'link-fg'].map(role => ({
    value: palette.getPropertyValue('--palette-' + role).trim(),
    label: role,
  }));
  const [color, setColor] = useState(pens[3].value);
  const [custom, setCustom] = useState(pens[3].value);
  // A new key loads the picked colour into the open editor.
  const [picks, setPicks] = useState(0);
  return (
    <Example id="color-picker" title="Color picker" summary="A swatch, pen presets or an open editor." files={['ColorPicker']}>
      <Field label="Swatch"><ColorPicker label="Swatch" color={color} onColor={setColor} /></Field>
      <Field label="Presets"><ColorPicker label="Custom colour" color={color} onColor={setColor} presets={pens} /></Field>
      <Field label="Inline"><ColorPicker key={picks} inline label="Inline colour" color={custom} onColor={setCustom}
        onPick={() => { setCustom(pens[0].value); setPicks(picks + 1); }} /></Field>
    </Example>
  );
}

function FormLabels() {
  const [name, setName] = useState('Workspace');
  return (
    <Example id="form-label" title="Form label" summary="A settings row with a hint and save status." files={['FormLabel']}>
      <div className="grid w-full min-w-0 max-w-xl gap-(--layout-md)">
        <FormLabel label="With hint" hint="Shown in the session list." tag={<span className="text-dialog-hint"> optional</span>}>
          <Input value={name} onChange={(event) => setName(event.target.value)} />
        </FormLabel>
        {saveStates.map((status) => (
          <FormLabel key={status} label={`Status ${status}`} status={status}>
            <Input value={name} onChange={(event) => setName(event.target.value)} />
          </FormLabel>
        ))}
      </div>
    </Example>
  );
}

export function Controls() {
  return (
    <>
      <Buttons />
      <Inputs />
      <Textareas />
      <Searches />
      <Checkboxes />
      <RadioGroups />
      <Toggles />
      <ToggleGroups />
      <Switches />
      <RangeSliders />
      <LevelSliders />
      <Selects />
      <ColorPickers />
      <FormLabels />
    </>
  );
}
