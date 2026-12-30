import { useRef, useState, type ComponentProps, type ReactNode } from 'react';
import {
  ArrowOutIcon, ChevronIcon, CodeIcon, MicIcon, PlusIcon, SearchIcon, SendIcon, SideBySideIcon, StackedIcon, StopIcon,
  ThinkingLevelIcon, TimelineIcon,
} from '@/components/icons';
import { Button, CloseButton, InlineButton, LoadMore, SidebarToggle } from '@/components/ui/button';
import { textFaces as faces, textSizes, iconSizes } from '@/components/ui/button-variants';
import { Checkbox } from '@/components/ui/checkbox';
import { iconSize } from '@/components/ui/classes';
import { ColorPicker } from '@/components/ui/color-picker';
import { CopyButton } from '@/components/ui/copy-button';
import { FormLabel } from '@/components/ui/form-label';
import { CommitInput, Input } from '@/components/ui/input';
import { Label } from '@/components/ui/label';
import { LevelSlider } from '@/components/ui/level-slider';
import { RadioGroup } from '@/components/ui/radio-group';
import { RangeSlider } from '@/components/ui/range-slider';
import { SearchInput, SearchTrigger } from '@/components/ui/search-input';
import { Select } from '@/components/ui/select';
import { SettingsSearch } from '@/components/ui/settings-search';
import { Switch } from '@/components/ui/switch';
import { Textarea } from '@/components/ui/textarea';
import { Toggle } from '@/components/ui/toggle';
import { ToggleGroup, ToggleGroupItem } from '@/components/ui/toggle-group';
import { Example } from './Example';

const metaSizes = ['default', 'sm', 'inline'] as const;
const composerFaces = [
  ['composer', 'Dictate', <MicIcon key="mic" />],
  ['composer-starting', 'Starting', <MicIcon key="mic" />],
  ['composer-recording', 'Recording', <MicIcon key="mic" />],
  ['composer-send', 'Send', <SendIcon key="send" />],
  ['composer-stop', 'Stop', <StopIcon key="stop" />],
] as const;
const groupVariants = ['default', 'segments', 'picker', 'spaced'] as const;
const saveStates = ['idle', 'dirty', 'saving', 'saved', 'error'] as const;
const levels = ['low', 'medium', 'high', 'max'] as const;
const levelHints = new Map<string, string>([['low', 'Fast'], ['medium', 'Balanced'], ['high', 'Thorough'], ['max', 'Hard problems']]);
const options = [
  { value: 'local', label: 'Local' },
  { value: 'remote', label: 'Remote' },
  { value: 'shared', label: 'Shared' },
];
function Row({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div className="flex w-full min-w-0 flex-wrap items-center gap-(--layout-md)">
      <span className="w-full shrink-0 face-app type-control-caption text-dialog-hint sm:w-24">{label}</span>
      {children}
    </div>
  );
}

function Field({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div className="grid w-64 max-w-full min-w-0 content-start gap-(--layout-xs)">
      <span className="face-app type-control-caption text-dialog-hint">{label}</span>
      {children}
    </div>
  );
}

function Buttons() {
  const [open, setOpen] = useState(true);
  const [presses, setPresses] = useState(0);
  const press = () => setPresses((count) => count + 1);
  return (
    <Example id="button" title="Button" summary="Text, icon, link and bar actions." files={['button']}>
      {faces.map((variant) => (
        <Row key={variant} label={variant}>
          <div className="flex flex-wrap items-center gap-(--layout-sm)">
          {textSizes.map((size) => <Button key={size} type="button" variant={variant} size={size} onClick={press}>{size}</Button>)}
          <Button type="button" variant={variant} disabled>disabled</Button>
          </div>
          <div className="flex items-center gap-(--layout-icon-gap)">
          {iconSizes.map((size) => (
            <Button key={size} variant={variant} size={size} aria-label={`${variant} ${size}`} title={size} onClick={press}>
              <PlusIcon className={iconSize.action} />
            </Button>
          ))}
          <Button variant={variant} size="icon" aria-label={`${variant} disabled`} title="disabled" disabled><PlusIcon className={iconSize.action} /></Button>
          </div>
        </Row>
      ))}
      <Row label="press">
        <Button type="button" variant="outline" pressEffect="none" onClick={press}>No scale</Button>
        <Button variant="ghost" size="icon" align="trailing" aria-label="Trailing" title="Trailing" onClick={press}><ChevronIcon className={iconSize.action} /></Button>
        <span role="status" className="face-app type-control-detail text-dialog-hint">Pressed {presses}</span>
      </Row>
      {(['meta', 'meta-picker'] as const).map((variant) => (
        <Row key={variant} label={variant}>
          {metaSizes.map((size) => <Button key={size} variant={variant} size={size} onClick={press}>{size}</Button>)}
        </Row>
      ))}
      <Row label="link">
        <Button variant="link" onClick={press}>link</Button>
        <Button variant="link" size="caption" onClick={press}>caption</Button>
        <Button variant="link-token" onClick={press}>link-token</Button>
        <Button variant="link-token" size="caption" onClick={press}>token caption</Button>
        <Button variant="link-band" onClick={press}>link-band</Button>
        <Button variant="link-tally" onClick={press}>link-tally</Button>
        <Button variant="external-link" aria-label="External link" title="External link" onClick={press}><ArrowOutIcon className={iconSize.action} /></Button>
        <InlineButton onPress={press} aria-label="Inline button" className="face-app type-control-detail text-accent-ink">Inline button</InlineButton>
        <Button variant="plain" className="face-app type-control-detail" onClick={press}>plain</Button>
      </Row>
      <Row label="composer">
        {composerFaces.map(([variant, label, icon]) => (
          <Button key={variant} variant={variant} aria-label={label} title={label} onClick={press}>{icon}</Button>
        ))}
        <Button variant="composer-send" aria-label="Send disabled" title="Send disabled" disabled><SendIcon /></Button>
      </Row>
      <Row label="band">
        <div className="flex min-h-(--vis-pane-header-height) max-w-full flex-wrap border border-edge">
          <SidebarToggle open={open} onOpenChange={setOpen} />
          <CloseButton size="band-leading" aria-label="Back" onClick={press} />
          <Button variant="band" onClick={press}>Band</Button>
          <Button variant="band-primary" onClick={press}>Primary</Button>
          <Button variant="band" size="icon" aria-label="Band icon" onClick={press}><SearchIcon className={iconSize.action} /></Button>
          <CloseButton size="band" aria-label="Close band" onClick={press} />
        </div>
      </Row>
      <Row label="close">
        <CloseButton aria-label="Close" onClick={press} />
        <CloseButton size="sm" aria-label="Close small" onClick={press} />
        <CloseButton aria-label="Close disabled" disabled />
      </Row>
      <Row label="navigation">
        <Button variant="pdf-pager" aria-label="Previous page" onClick={press}><ChevronIcon back className={iconSize.row} /></Button>
        <Button variant="pdf-pager" size="inline" onClick={press}>100%</Button>
        <Button variant="calendar-nav" onClick={press}>Today</Button>
        <Button variant="diff-action" onClick={press}>Diff action</Button>
        <Button variant="team-timeline" aria-label="Timeline" title="Timeline" aria-pressed={open} onClick={() => setOpen(!open)}><TimelineIcon className={iconSize.row} /></Button>
      </Row>
      <Row label="row">
        <div className="grid min-w-0 flex-1 gap-(--layout-sm) face-app type-control-detail">
          <Button variant="execution" onClick={press}>execution</Button>
          <Button variant="agent-row" onClick={press}>agent-row</Button>
          <div className="relative border border-edge p-(--layout-sm)">surface<Button variant="surface" aria-label="Surface" onClick={press} /></div>
          <div className="relative p-(--layout-sm)">team-fold<Button variant="team-fold" aria-label="Team fold" onClick={press} /></div>
          <LoadMore aria-label="Load more" onClick={press}>Load 20 more</LoadMore>
          <LoadMore aria-label="Retry loading" variant="destructive" onClick={press}>Retry loading</LoadMore>
          <LoadMore aria-label="All items loaded">All 40 items</LoadMore>
        </div>
      </Row>
    </Example>
  );
}

function failCopy(): Promise<string> {
  return Promise.reject(new Error('Example failure.'));
}

function slowCopy(): Promise<string> {
  return new Promise((resolve) => { window.setTimeout(() => resolve('Slow copy'), 1500); });
}

function CopyButtons() {
  return (
    <Example id="copy-button" title="Copy button" summary="Copies a value and shows the result." files={['copy-button']}>
      <Row label="icon">
        <CopyButton value="Default" label="Copy" />
        <CopyButton value="Small" label="Copy small" size="sm" />
        <CopyButton value="Fixed" label="Copy source" fixedIcon={<CodeIcon className={iconSize.action} />} />
        <CopyButton value="Edge" label="Copy at edge" variant="edge" />
        <CopyButton value="Disabled" label="Copy disabled" disabled />
      </Row>
      <Row label="value">
        <CopyButton value="session-42" label="Copy session">session-42</CopyButton>
        <CopyButton value="session-42" label="Copy small session" size="sm">session-42</CopyButton>
        <CopyButton value="session-42" label="Copy disabled session" disabled>Disabled</CopyButton>
      </Row>
      <Row label="result">
        <CopyButton value={slowCopy} label="Copy slowly">Slow</CopyButton>
        <CopyButton value={failCopy} label="Copy with failure">Failure</CopyButton>
      </Row>
    </Example>
  );
}

function Inputs() {
  const [text, setText] = useState('Vis');
  const [saved, setSaved] = useState('Workspace');
  return (
    <Example id="input" title="Input" summary="One line of text with an optional icon or action." files={['input']}>
      <Field label="Default"><Input aria-label="Default" value={text} onChange={(event) => setText(event.target.value)} /></Field>
      <Field label="Placeholder"><Input aria-label="Placeholder" placeholder="Name" /></Field>
      <Field label="Icon"><Input aria-label="Icon" placeholder="Find" icon={<SearchIcon className={iconSize.row} />} /></Field>
      <Field label="Action">
        <Input aria-label="Action" value={text} onChange={(event) => setText(event.target.value)} action={<CopyButton size="sm" value={text} label="Copy text" />} />
      </Field>
      <Field label="Action outside">
        <Input aria-label="Action outside" value={text} onChange={(event) => setText(event.target.value)} actionOutside
          action={<Button type="button" variant="outline" size="sm" onClick={() => setText('')}>Clear</Button>} />
      </Field>
      <Field label="Password"><Input aria-label="Password" type="password" autoComplete="off" defaultValue="example" /></Field>
      <Field label="Invalid"><Input aria-label="Invalid" aria-invalid defaultValue="Not valid" /></Field>
      <Field label="Disabled"><Input aria-label="Disabled" disabled defaultValue="Locked" /></Field>
      <Field label="Bare"><Input aria-label="Bare" size="none" inputClassName="w-full bg-transparent face-app type-field" defaultValue="No frame" /></Field>
      <Field label={`Saves on Enter: ${saved}`}><CommitInput aria-label="Commit" value={saved} onCommit={setSaved} required /></Field>
    </Example>
  );
}

function Textareas() {
  return (
    <Example id="textarea" title="Textarea" summary="Longer text at a fixed or growing height." files={['textarea']}>
      <Field label="Default"><Textarea aria-label="Default text" placeholder="Write a note" /></Field>
      <Field label="Auto grow"><Textarea aria-label="Growing text" autoGrow defaultValue={'First line\nSecond line'} /></Field>
      <Field label="Invalid"><Textarea aria-label="Invalid text" aria-invalid defaultValue="Too short" /></Field>
      <Field label="Disabled"><Textarea aria-label="Disabled text" disabled defaultValue="Locked" /></Field>
    </Example>
  );
}

function Searches() {
  const [query, setQuery] = useState('gateway');
  const [open, setOpen] = useState(false);
  const field = { value: query, onClear: () => setQuery(''), onChange: (event: { target: { value: string } }) => setQuery(event.target.value) };
  return (
    <Example id="search-input" title="Search input" summary="A query with a path, actions and a clear mark." files={['search-input']}>
      <div className="grid w-full min-w-0 max-w-xl">
        <SearchInput {...field} aria-label="Search" placeholder="Search" />
        <SearchInput {...field} aria-label="Search files" placeholder="Search files"
          breadcrumbs={<span className="shrink-0 face-app type-control-detail">src /</span>}
          actions={<Button variant="ghost" size="icon" aria-label="Add" title="Add" onClick={() => setQuery('new')}><PlusIcon /></Button>} />
        {open
          ? <SearchInput {...field} aria-label="Search sessions" placeholder="Search sessions" onCloseSearch={() => setOpen(false)} />
          : <SearchTrigger label="Open search" onPress={() => setOpen(true)} />}
        <SearchTrigger label="Search unavailable" onPress={null} />
      </div>
    </Example>
  );
}

function SettingsSearches() {
  const [query, setQuery] = useState('');
  const input = useRef<HTMLInputElement>(null);
  const shortcutInput = useRef<HTMLInputElement>(null);
  const field = { value: query, onChange: setQuery, onClear: () => setQuery('') };
  return (
    <Example id="settings-search" title="Settings search" summary="Filters settings. Escape clears the query." files={['settings-search']}>
      <div className="grid w-full min-w-0 max-w-xl">
        <SettingsSearch {...field} inputRef={input} />
        <SettingsSearch {...field} inputRef={shortcutInput} shortcut />
      </div>
    </Example>
  );
}

function Checkboxes() {
  const [checked, setChecked] = useState(true);
  const [mixed, setMixed] = useState<boolean | 'indeterminate'>('indeterminate');
  return (
    <Example id="checkbox" title="Checkbox" summary="An independent choice, with a mixed state." files={['checkbox']}>
      <div className="grid w-64 max-w-full gap-(--layout-sm)">
        <Checkbox checked={checked} onCheckedChange={setChecked}>Row</Checkbox>
        <Checkbox checked={mixed} onCheckedChange={setMixed}>Mixed</Checkbox>
        <Checkbox checked={false} disabled>Disabled</Checkbox>
      </div>
      <Checkbox variant="bare" checked={checked} onCheckedChange={setChecked}>Bare</Checkbox>
      <Checkbox variant="bare" checked disabled>Bare disabled</Checkbox>
      <Checkbox variant="icon" aria-label="Icon only" checked={checked} onCheckedChange={setChecked} />
    </Example>
  );
}

function RadioGroups() {
  const [one, setOne] = useState<string | string[]>('local');
  const [many, setMany] = useState<string | string[]>(['local', 'shared']);
  return (
    <Example id="radio-group" title="Radio group" summary="One choice or several from a short list." files={['radio-group']}>
      <Field label="Single"><RadioGroup id="design-radio-one" label="Single" options={options} value={one} disabled={false} onChange={setOne} /></Field>
      <Field label="Multiple"><RadioGroup id="design-radio-many" label="Multiple" options={options} value={many} disabled={false} onChange={setMany} /></Field>
      <Field label="Disabled"><RadioGroup id="design-radio-off" label="Disabled" options={options} value="remote" disabled onChange={setOne} /></Field>
    </Example>
  );
}

function Toggles() {
  const [pressed, setPressed] = useState(true);
  return (
    <Example id="toggle" title="Toggle" summary="A button that stays pressed." files={['toggle']}>
      <Toggle pressed={pressed} onPressedChange={setPressed}>{pressed ? 'Pressed' : 'Released'}</Toggle>
      <Toggle>Uncontrolled</Toggle>
      <Toggle disabled>Disabled</Toggle>
      <Toggle pressed disabled>Pressed disabled</Toggle>
    </Example>
  );
}

function ToggleGroups() {
  const [value, setValue] = useState('local');
  const [values, setValues] = useState(['local', 'shared']);
  const [layout, setLayout] = useState('stacked');
  const items = options.map((option) => <ToggleGroupItem key={option.value} value={option.value}>{option.label}</ToggleGroupItem>);
  return (
    <Example id="toggle-group" title="Toggle group" summary="Joined or spaced choices with arrow keys." files={['toggle-group']}>
      {groupVariants.map((variant) => (
        <Row key={variant} label={variant}>
          <ToggleGroup type="single" variant={variant} aria-label={variant} value={value} onValueChange={setValue}>{items}</ToggleGroup>
        </Row>
      ))}
      <Row label="plain">
        <ToggleGroup type="single" variant="plain" aria-label="Layout" className="icon-row" value={layout} onValueChange={setLayout}>
          <ToggleGroupItem value="stacked" asChild>
            <Button variant="ghost" size="icon" aria-label="Stacked" title="Stacked" className="aria-checked:text-accent-ink"><StackedIcon className={iconSize.action} /></Button>
          </ToggleGroupItem>
          <ToggleGroupItem value="split" asChild>
            <Button variant="ghost" size="icon" aria-label="Split" title="Split" className="aria-checked:text-accent-ink"><SideBySideIcon className={iconSize.action} /></Button>
          </ToggleGroupItem>
        </ToggleGroup>
      </Row>
      <Row label="multiple">
        <ToggleGroup type="multiple" aria-label="Multiple" value={values} onValueChange={setValues}>{items}</ToggleGroup>
      </Row>
      <Row label="disabled">
        <ToggleGroup type="single" disabled aria-label="Disabled" value={value} onValueChange={setValue}>{items}</ToggleGroup>
      </Row>
    </Example>
  );
}

function Switches() {
  const [checked, setChecked] = useState(true);
  return (
    <Example id="switch" title="Switch" summary="Turns a setting on or off at once." files={['switch']}>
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

function RangeSliders() {
  const [value, setValue] = useState(40);
  const range: ComponentProps<typeof RangeSlider> = { min: 0, max: 100, value, onChange: (event) => setValue(event.target.valueAsNumber) };
  return (
    <Example id="range-slider" title="Range slider" summary="A number on a continuous track." files={['range-slider']}>
      <Field label={`Horizontal: ${value}`}><RangeSlider {...range} aria-label="Horizontal" /></Field>
      <Field label="Disabled"><RangeSlider {...range} aria-label="Disabled" disabled /></Field>
      <Field label="Vertical"><RangeSlider {...range} aria-label="Vertical" aria-orientation="vertical" className="h-28 w-11" /></Field>
    </Example>
  );
}

function LevelSliders() {
  const [level, setLevel] = useState('medium');
  return (
    <Example id="level-slider" title="Level slider" summary="One level of an ordered list." files={['level-slider']}>
      <Field label="Icon and hint">
        <LevelSlider label="Thinking" icon={<ThinkingLevelIcon className={iconSize.row} />} levels={levels} value={level}
          hint={(next) => levelHints.get(next)} onPick={setLevel} />
      </Field>
      <Field label="Plain"><LevelSlider label="Effort" levels={levels} value={level} onPick={setLevel} /></Field>
      <Field label="One level"><LevelSlider label="Fixed effort" levels={['standard']} value="standard" onPick={setLevel} /></Field>
    </Example>
  );
}

function Selects() {
  const [value, setValue] = useState('local');
  const [empty, setEmpty] = useState('');
  const [values, setValues] = useState(['local']);
  return (
    <Example id="select" title="Select" summary="One choice or a filter in an anchored list." files={['select']}>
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
    value: palette.getPropertyValue('--vis-color-' + role).trim(),
    label: role,
  }));
  const [color, setColor] = useState(pens[3].value);
  const [custom, setCustom] = useState(pens[3].value);
  // A new key loads the picked colour into the open editor.
  const [picks, setPicks] = useState(0);
  return (
    <Example id="color-picker" title="Color picker" summary="A swatch, pen presets or an open editor." files={['color-picker']}>
      <Field label="Swatch"><ColorPicker label="Swatch" color={color} onColor={setColor} /></Field>
      <Field label="Presets"><ColorPicker label="Custom colour" color={color} onColor={setColor} presets={pens} /></Field>
      <Field label="Inline"><ColorPicker key={picks} inline label="Inline colour" color={custom} onColor={setCustom}
        onPick={() => { setCustom(pens[0].value); setPicks(picks + 1); }} /></Field>
    </Example>
  );
}

function Labels() {
  return (
    <Example id="label" title="Label" summary="Names one field." files={['label']}>
      <div className="grid w-64 max-w-full gap-(--layout-xs)">
        <Label htmlFor="design-label">Project name</Label>
        <Input id="design-label" defaultValue="Vis" />
      </div>
      <Label asChild><span>Label as text</span></Label>
    </Example>
  );
}

function FormLabels() {
  const [name, setName] = useState('Workspace');
  return (
    <Example id="form-label" title="Form label" summary="A settings row with a hint and save status." files={['form-label']}>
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
      <CopyButtons />
      <Inputs />
      <Textareas />
      <Searches />
      <SettingsSearches />
      <Checkboxes />
      <RadioGroups />
      <Toggles />
      <ToggleGroups />
      <Switches />
      <RangeSliders />
      <LevelSliders />
      <Selects />
      <ColorPickers />
      <Labels />
      <FormLabels />
    </>
  );
}
