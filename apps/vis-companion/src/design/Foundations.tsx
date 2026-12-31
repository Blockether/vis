import { foundations } from './designIndex';
import { useState } from 'react';
import { ChevronIcon, CloseIcon, SearchIcon, SidebarIcon } from '@/components/Icons/Icons';
import { iconSize } from '@/lib/ui/classes';
import { Button, ButtonBase } from '@/components/Button/Button';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { Section, Variables } from './Example';
import { directoryNames } from './tokens';
import { paletteNames, primary } from './properties';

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
    <Section {...foundations.palette} summary="Nine colours define each theme. The remaining roles follow the palette." variables={paletteNames}>
      <div className="grid w-full grid-cols-3 gap-(--layout-sm) lg:grid-cols-9">
        {primary.map(role => <div key={role} className="min-w-0 type-control-caption">
          <div className="mb-(--layout-sm) h-(--layout-tray) border border-edge" style={{ backgroundColor: 'var(--palette-' + role + ')' }} />
          {role}
        </div>)}
      </div>
    </Section>
    <Section {...foundations.typography} summary="Each size has a matching line height." variables={scaleVariables}>
      <dl className="grid w-full gap-(--layout-md)">
        {scale.map(({ name, role }) => <div key={name} className="flex items-baseline gap-(--layout-md)">
          <dt className="w-20 shrink-0 emphasis-strong">{name}</dt>
          <dd className={role}>Workspace</dd>
          <dd className="ml-auto hidden text-dialog-hint sm:block"><code>{role}</code></dd>
        </div>)}
      </dl>
    </Section>
    <Section {...foundations.spacing} summary="Gaps and insets." variables={spacing}>
      <dl className="grid w-full gap-(--layout-md)">
        {spacing.map(name => <div key={name} className="flex items-center gap-(--layout-md)">
          <dt className="w-20 shrink-0 emphasis-strong">{name.slice('--space-'.length).toUpperCase()}</dt>
          <dd className="flex min-w-0 flex-1 items-center justify-between">
            <span aria-hidden="true" className="h-(--layout-sm) bg-accent" style={{ width: 'var(' + name + ')' }} />
            <code className="text-dialog-hint">{name}</code>
          </dd>
        </div>)}
      </dl>
    </Section>
    <Section {...foundations.layout} summary="Default heights for mouse and touch." variables={heights.map(({ size }) => '--height-' + size)}>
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
    </Section>
    <Section {...foundations.iconSizes} summary="Toolbar actions, rows and small marks." variables={icons.map(({ role }) => '--icon-' + role)}>
      <dl className="grid w-full gap-(--layout-md)">
        {icons.map(({ size, role, Icon }) => <div key={role} className="flex items-center gap-(--layout-md)">
          <dt className="w-20 shrink-0 emphasis-strong">{size}</dt>
          <dd className="flex min-w-0 flex-1 items-center justify-between">
            <span className="grid size-(--layout-xl) place-items-center"><Icon className={iconSize[role]} /></span>
            <code className="text-dialog-hint">--icon-{role}</code>
          </dd>
        </div>)}
      </dl>
    </Section>
    <Directory />
  </>;
}

function Directory() {
  const [expanded, setExpanded] = useState(false);
  const [query, setQuery] = useState('');
  const matching = directoryNames(query);
  const searching = !!query.trim();
  const count = matching.global.length + matching.semantic.length;
  const label = count === 1 ? 'result' : 'results';
  return <article id={foundations.variables.id} data-example={foundations.variables.title} className="min-w-0 border-b border-edge py-(--layout-xxl)">
    <h3 className="type-subhead emphasis-heading">
      <ButtonBase type="button" aria-expanded={expanded} aria-controls="variable-list" onClick={() => setExpanded(!expanded)}
        className="app-focus-ring flex min-h-(--height-lg) w-full items-center gap-(--layout-sm) hover:text-accent-ink">
        <ChevronIcon open={expanded} className={iconSize.row} />All variables
      </ButtonBase>
    </h3>
    <div id="variable-list" hidden={!expanded}>
      <p className="mb-(--layout-lg) mt-(--layout-xs) text-dialog-hint">Global variables set base colours and scales. Semantic variables apply them to the interface.</p>
      <div className="border border-edge bg-panel">
        <SearchInput placeholder="Filter variables" aria-label="Filter variables" value={query} onClear={() => setQuery('')} onChange={event => setQuery(event.target.value)} />
        <div className="px-(--layout-sm) pb-(--layout-sm)">
          {searching && <p role="status" className="pb-(--layout-sm) text-dialog-hint">{count} {label}</p>}
          {expanded && <>
            <VariableGroup title="Global" names={matching.global} searching={searching} />
            <VariableGroup title="Semantic" names={matching.semantic} searching={searching} />
          </>}
        </div>
      </div>
    </div>
  </article>;
}

function VariableGroup({ title, names, searching }: { title: string; names: string[]; searching: boolean }) {
  const [open, setOpen] = useState(false);
  if (!names.length) return null;
  const expanded = searching || open;
  return <section className="border-t border-edge">
    <h4 className="type-title emphasis-heading">
      {searching ? title : <ButtonBase type="button" aria-expanded={expanded} onClick={() => setOpen(!open)}
        className="app-focus-ring flex min-h-(--height-lg) w-full items-center gap-(--layout-sm) hover:text-accent-ink">
        <ChevronIcon open={expanded} className={iconSize.row} />{title}
        <span className="ml-auto type-ui text-dialog-hint">{names.length}</span>
      </ButtonBase>}
    </h4>
    {expanded && <Variables names={names} />}
  </section>;
}
