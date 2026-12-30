import { useRef, useState } from 'react';
import { CloseIcon, SearchIcon, SidebarIcon } from '@/components/Icons/Icons';
import { iconSize } from '@/lib/ui/classes';
import { Button } from '@/components/Button/Button';
import { Closable } from '@/components/Closable/Closable';
import { DictateButton } from '@/components/DictateButton/DictateButton';
import { DraftActions } from '@/components/DraftActions/DraftActions';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { Textarea } from '@/components/Textarea/Textarea';
import { Example, Variables } from './Example';
import { names, roles } from './tokens';

const primary = ['bg', 'surface', 'fg', 'primary', 'primary-fg', 'ok', 'err', 'warning', 'link-fg'];
const scale = [
  'type-display', 'type-head', 'type-subhead', 'type-message', 'type-title', 'type-body', 'type-ui',
].map(role => ({ role, name: role.slice('type-'.length) }));
const scaleVariables = scale.flatMap(({ name }) => ['--text-' + name, '--leading-' + name]);

const spacing = ['xxl', 'xl', 'lg', 'md', 'sm', 'xs'].map(size => '--space-' + size);

const icons = [
  { size: 'LG', role: 'action', Icon: SidebarIcon },
  { size: 'MD', role: 'row', Icon: SearchIcon },
  { size: 'SM', role: 'mark', Icon: CloseIcon },
] as const;

const heights = [
  { size: 'lg', desktop: 28, use: 'Headers, tabs and rows' },
  { size: 'md', desktop: 28, use: 'Buttons and fields' },
  { size: 'sm', desktop: 24, use: 'Small actions' },
] as const;

export function Foundations() {
  return <>
    <Example id="palette" title="Colours" summary="Nine colours define each theme. The remaining roles follow the palette." variables={roles('palette')}>
      <div className="grid w-full grid-cols-3 gap-(--layout-sm) lg:grid-cols-9">
        {primary.map(role => <div key={role} className="min-w-0 type-control-caption">
          <div className="mb-(--layout-sm) h-(--layout-tray) border border-edge" style={{ backgroundColor: 'var(--palette-' + role + ')' }} />
          {role}
        </div>)}
      </div>
    </Example>
    <Example id="typography" title="Typography" summary="Each size has a matching line height." variables={scaleVariables}>
      <dl className="grid w-full gap-(--layout-md)">
        {scale.map(({ name, role }) => <div key={name} className="flex items-baseline gap-(--layout-md)">
          <dt className="w-20 shrink-0 emphasis-strong">{name}</dt>
          <dd className={role}>Workspace</dd>
          <dd className="ml-auto hidden text-dialog-hint sm:block"><code>{role}</code></dd>
        </div>)}
      </dl>
    </Example>
    <Example id="spacing" title="Spacing" summary="Gaps and insets." variables={spacing}>
      <dl className="grid w-full gap-(--layout-md)">
        {spacing.map(name => <div key={name} className="flex items-center gap-(--layout-md)">
          <dt className="w-20 shrink-0 emphasis-strong">{name.slice('--space-'.length).toUpperCase()}</dt>
          <dd className="flex min-w-0 flex-1 items-center justify-between">
            <span aria-hidden="true" className="h-(--layout-sm) bg-accent" style={{ width: 'var(' + name + ')' }} />
            <code className="text-dialog-hint">{name}</code>
          </dd>
        </div>)}
      </dl>
    </Example>
    <Example id="layout" title="Layout" summary="Default heights for mouse and touch." variables={heights.map(({ size }) => '--height-' + size)}>
      <table className="w-full text-left type-ui">
        <thead className="text-dialog-hint">
          <tr>
            <th className="pr-(--layout-sm)">Size</th>
            <th>Desktop</th>
            <th>Mobile</th>
            <th className="hidden @md/preview:table-cell">Use</th>
            <th className="text-right">Variable</th>
          </tr>
        </thead>
        <tbody>
          {heights.map(({ size, use, desktop }) => <tr key={size}>
            <th scope="row" className="pt-(--layout-md) emphasis-strong">{size.toUpperCase()}</th>
            {(['desktop', 'mobile'] as const).map(device => (
              <td key={device} className="pt-(--layout-md)">
                <Button asChild variant="outline" className="pointer-events-none inline-flex items-center justify-center @max-sm/preview:min-w-0 @max-sm/preview:px-(--layout-sm)">
                  <span data-size={size} style={{ minHeight: device === 'mobile' ? 'var(--_mobile)' : desktop === 24 ? 'var(--_desktop-sm)' : 'var(--_desktop-md)' }}>
                    {device === 'mobile' ? 32 : desktop} px
                  </span>
                </Button>
              </td>
            ))}
            <td className="hidden pt-(--layout-md) @md/preview:table-cell">{use}</td>
            <td className="pt-(--layout-md) text-right text-dialog-hint"><code>--height-{size}</code></td>
          </tr>)}
        </tbody>
      </table>
    </Example>
    <Example id="icons" title="Icons" summary="Toolbar actions, rows and small marks." variables={icons.map(({ role }) => '--icon-' + role)}>
      <dl className="grid w-full gap-(--layout-md)">
        {icons.map(({ size, role, Icon }) => <div key={role} className="flex items-center gap-(--layout-md)">
          <dt className="w-20 shrink-0 emphasis-strong">{size}</dt>
          <dd className="flex min-w-0 flex-1 items-center justify-between">
            <span className="grid size-(--layout-xl) place-items-center"><Icon className={iconSize[role]} /></span>
            <code className="text-dialog-hint">--icon-{role}</code>
          </dd>
        </div>)}
      </dl>
    </Example>
  </>;
}

export function AttachedControls() {
  const [draft, setDraft] = useState('Draft');
  const field = useRef<HTMLTextAreaElement>(null);
  const [open, setOpen] = useState(true);
  return <>
    <Example id="closable" title="Closable" summary="A tab and a chip with separate actions for opening and closing." files={['Closable']}>
      <Closable face="tab" icon={<SearchIcon />} label="Search" selected={open}
        open={{ onClick: () => setOpen(true) }} close={{ 'aria-label': 'Close tab', onClick: () => setOpen(false) }} />
      <Closable face="chip" icon={<SearchIcon />} label="Search" open={{ onClick: () => setOpen(true) }}
        close={{ 'aria-label': 'Close chip', onClick: () => setOpen(false) }} />
    </Example>
    <Example id="draft-actions" title="Draft actions" summary="Save or clear a draft. The microphone is disabled in this example." files={['DraftActions', 'DictateButton']}>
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
