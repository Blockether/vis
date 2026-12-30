import { useRef, useState } from 'react';
import { SearchIcon } from '../components/icons';
import { iconSize } from '../components/ui/classes';
import { Closable } from '../components/ui/closable';
import { DictateButton } from '../components/ui/dictate-button';
import { DraftActions } from '../components/ui/draft-actions';
import { SearchInput } from '../components/ui/search-input';
import { Textarea } from '../components/ui/textarea';
import { Example, Variables } from './Example';
import { names, roles } from './tokens';

const primary = ['bg', 'surface', 'fg', 'primary', 'primary-fg', 'ok', 'err', 'warning', 'link-fg'];
const scale = [
  ['display', 'type-display'], ['head', 'type-page'], ['subhead', 'type-band'],
  ['message', 'type-markdown-title'], ['title', 'type-control-title'], ['body', 'type-control-copy'],
  ['ui', 'type-control-detail'], ['meta', 'type-control-caption'], ['chip', 'type-control-badge'],
];
const weights = ['emphasis-regular', 'emphasis-label', 'emphasis-heading', 'emphasis-strong', 'emphasis-brand', 'emphasis-display'];

export function Foundations() {
  const spacing = roles('space');
  return <>
    <Example id="palette" title="Colours" summary="Nine colours define each theme. The remaining roles follow the palette." variables={roles('color')}>
      <div className="grid w-full grid-cols-3 gap-(--layout-sm) lg:grid-cols-9">
        {primary.map(role => <div key={role} className="min-w-0 type-control-caption">
          <div className="mb-(--layout-sm) h-(--layout-tray) border border-edge" style={{ backgroundColor: 'var(--vis-color-' + role + ')' }} />
          {role}
        </div>)}
      </div>
    </Example>
    <Example id="typography" title="Typography" summary="Use a role to keep the size and line height together." variables={roles('font', 'weight', 'leading', 'text')}>
      <div className="grid w-full gap-(--layout-md)">
        {scale.map(([name, role]) => <div key={name} className="flex items-baseline gap-(--layout-md)">
          <span className="w-20 shrink-0 text-dialog-hint">{name}</span>
          <span className={role}>Vis Companion</span>
          <code className="ml-auto hidden text-dialog-hint sm:inline">{role}</code>
        </div>)}
        <div className="flex flex-wrap gap-(--layout-lg) border-t border-edge pt-(--layout-md)">
          {weights.map(role => <span className={role} key={role}>{role.slice('emphasis-'.length)}</span>)}
        </div>
        <code>Code · const ready = true</code>
      </div>
    </Example>
    <Example id="spacing" title="Spacing" summary="Use the scale for gaps and insets. Keep touch targets independent." variables={spacing}>
      <div className="grid w-full gap-x-(--layout-xxl) gap-y-(--layout-xs) md:grid-cols-2">
        {spacing.map(name => <div className="flex min-w-0 items-center gap-(--layout-sm)" key={name}>
          <div className="w-(--layout-hero) shrink-0">
            <div className="h-(--layout-sm) bg-accent" style={{ width: 'var(' + name + ')' }} />
          </div>
          <code>{name.slice('--vis-space-'.length)}</code>
        </div>)}
      </div>
    </Example>
    <Example id="layout" title="Layout" summary="Control height follows the pointer and viewport. The same row can have a larger touch area." variables={names.filter(name => /height|width|gap|target|radius|inset|margin|padding|edge/.test(name))}>
      {['control-height', 'compact-height', 'touch-target', 'row-height', 'header-height'].map(role =>
        <div className="flex items-center border border-edge-strong px-(--layout-sm)" key={role} style={{ height: 'var(--vis-' + role + ')' }}>{role}</div>)}
    </Example>
    <Example id="icons" title="Icons" summary="Choose a size by its use in the interface." variables={roles('icon')}>
      {Object.entries(iconSize).map(([name, size]) => <div className="flex items-center gap-(--layout-sm)" key={name}>
        <SearchIcon className={size} />{name}
      </div>)}
    </Example>
  </>;
}

export function AttachedControls() {
  const [draft, setDraft] = useState('Draft');
  const field = useRef<HTMLTextAreaElement>(null);
  const [open, setOpen] = useState(true);
  return <>
    <Example id="closable" title="Closable" summary="A tab and a chip with separate actions for opening and closing." files={['closable']}>
      <Closable face="tab" icon={<SearchIcon />} label="Search" selected={open}
        open={{ onClick: () => setOpen(true) }} close={{ 'aria-label': 'Close tab', onClick: () => setOpen(false) }} />
      <Closable face="chip" icon={<SearchIcon />} label="Search" open={{ onClick: () => setOpen(true) }}
        close={{ 'aria-label': 'Close chip', onClick: () => setOpen(false) }} />
    </Example>
    <Example id="draft-actions" title="Draft actions" summary="Save or clear a draft. The microphone is disabled in this example." files={['draft-actions', 'dictate-button']}>
      <Textarea ref={field} aria-label="Draft" value={draft} onChange={event => setDraft(event.target.value)} />
      <DraftActions field={field} submitLabel="Save" disabled={!draft} onChange={setDraft} onBusy={() => {}}
        cancelLabel="Clear" onCancel={() => setDraft('')} onSave={() => setDraft(draft.trim())} />
      <DictateButton disabled sid="example" client={{ transcribeVoice: async () => { throw new Error('No microphone'); } }}
        onText={setDraft} onBusy={() => {}} onError={() => {}} />
    </Example>
  </>;
}

export function Directory() {
  const [query, setQuery] = useState('');
  const matching = names.filter(name => name.includes(query.toLowerCase().trim()));
  return <Example id="variables" title="All variables" summary="Copy a CSS reference. An initial value leaves the choice to the component.">
    <div className="w-full">
      <SearchInput placeholder="Filter variables" aria-label="Filter variables" value={query} onClear={() => setQuery('')} onChange={event => setQuery(event.target.value)} />
      <p className="py-(--layout-sm) text-dialog-hint">{matching.length} of {names.length} variables</p>
      <Variables names={matching} />
    </div>
  </Example>;
}
