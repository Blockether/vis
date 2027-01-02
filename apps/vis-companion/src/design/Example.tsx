import { Separator } from '@/components/Separator';
import { Button } from '@/components/Button';
import { useLayoutEffect, useState, type ReactNode } from 'react';
import { SyntaxCodeBlock } from '@/components/SyntaxCodeBlock';
import { CodeIcon, ViewOptionsIcon } from '@/components/Icons';
import { iconSize } from '@/lib/ui/classes';
import { ButtonBase } from '@/components/Button';
import { Tabs } from '@/components/Tabs';
import { role } from './designIndex';
import { variables as roles } from './groups';

const copySize = 'size-(--icon-chip) [&_svg]:size-(--icon-chip)';

export function Variables({ names }: { names: string[] }) {
  const [values, setValues] = useState<string[]>([]);
  useLayoutEffect(() => {
    const read = () => {
      const current = getComputedStyle(document.documentElement);
      setValues(names.map(name => current.getPropertyValue(name).trim() || 'initial'));
    };
    read();
    const observer = new MutationObserver(read);
    observer.observe(document.documentElement, { attributes: true, attributeFilter: ['data-theme', 'style'] });
    window.addEventListener('resize', read);
    return () => { observer.disconnect(); window.removeEventListener('resize', read); };
  }, [names]);
  return <dl className="w-full divide-y divide-edge type-ui">
    {names.map((name, index) => <div key={name} data-variable={name} className="flex flex-wrap items-center justify-between gap-(--layout-sm) py-(--layout-sm)">
      <dt className="flex min-w-0 items-center gap-(--layout-sm)">
        {name.startsWith('--palette-') && <span className="size-(--icon-action) shrink-0 border border-edge" style={{ backgroundColor: 'var(' + name + ')' }} />}
        <code className="break-all">{name}</code>
        <Button size="sm" className={copySize} label={'Copy ' + name} copy={'var(' + name + ')'} />
      </dt>
      <dd className="max-w-full break-all text-dialog-hint">{values[index]}</dd>
    </div>)}
  </dl>;
}

export function Row({ label, children, compact }: { label: string; children: ReactNode; compact?: boolean }) {
  return (
    <div className={'grid w-full min-w-0 items-center gap-x-(--layout-lg) gap-y-(--layout-sm) ' +
      (compact ? 'grid-cols-[min(8rem,40%)_minmax(0,1fr)]' : '@md/preview:grid-cols-[8rem_minmax(0,1fr)]')}>
      <span data-variant-label className="type-ui emphasis-strong wrap-anywhere">{label}</span>
      <div className="flex min-w-0 flex-wrap items-center icon-row gap-y-(--layout-md)">{children}</div>
    </div>
  );
}

/** A row whose control takes the width of a form. */
export function Field({ label, children }: { label: string; children: ReactNode }) {
  return <Row label={label}><div className="grid w-full min-w-0 max-w-sm">{children}</div></Row>;
}

/** One live sample. Its settings stay interactive even when the sample is disabled. */
export function Preview({ controls, children }: { controls: ReactNode; children: ReactNode }) {
  return (
    <div className="mx-auto grid w-full min-w-0 max-w-sm gap-(--layout-lg)">
      <div data-sample className="flex min-h-(--layout-control-height) min-w-0 items-center justify-center gap-(--layout-md)">
        {children}
      </div>
      <div data-controls className="flex min-w-0 flex-wrap items-center justify-center gap-x-(--layout-lg) gap-y-(--layout-xs)">
        {controls}
      </div>
    </div>
  );
}

type Variants = {
  choices: readonly { id: string; label: string }[];
  selected: string;
  onSelect: (id: string) => void;
};

type Body = {
  summary: string; children: ReactNode;
  /** The public variables of this section. */
  variables?: string[];
  variants?: Variants;
};

/** The section of one folder in `src/components/`. It links to `#<name>`. */
export function Example({ component, ...body }: Body & { component: string }) {
  return <Section id={role(component)} title={component} source={component} variables={roles.get(component)} {...body} />;
}

// The static manual disallows executable frames, blob images and inline SVG
// styles. Keep the script and variables available for these local previews.
const localPreviews = new Set(['PluginFrame', 'Visualization', 'VisualizationComment', 'MermaidBlock', 'AttachmentFileActions']);

/** One entry of the page: its live preview, its variables and its source. */
export function Section({ id, title, source: name, summary, children, variables = [], variants }: Body & { id: string; title: string; source?: string }) {
  const [detail, setDetail] = useState<'Variables' | 'Script'>();
  function action(name: 'Variables' | 'Script') {
    const Icon = name === 'Variables' ? ViewOptionsIcon : CodeIcon;
    return <ButtonBase type="button" aria-label={name} title={name} aria-pressed={detail === name}
      aria-controls={id + '-detail'} onClick={() => setDetail(detail === name ? undefined : name)}
      className="app-focus-ring inline-flex h-(--height-lg) px-(--layout-xs) sm:px-(--layout-sm) items-center justify-center gap-(--layout-xs) type-ui emphasis-strong text-dialog-hint hover:text-accent-ink aria-pressed:text-accent-ink">
      <Icon className={iconSize.mark} />{name}
    </ButtonBase>;
  }
  const actions = (variables.length > 0 || name) && (
    <div className="ml-auto flex shrink-0 items-center">
      {variables.length > 0 && action('Variables')}
      {variables.length > 0 && name &&
        <Separator />}
      {name && action('Script')}
    </div>
  );
  const local = document.documentElement.dataset.reference && name && localPreviews.has(name);
  const preview = <>
    <div hidden={!!detail}>
      <div data-preview className={'@container/preview flex min-w-0 flex-wrap items-center gap-(--layout-lg) p-(--layout-lg)' +
        (variants ? ' min-h-40 justify-center' : '')}>
        {local ? <p>Open the local design system for a live preview. The script and variables are available here.</p> : children}
      </div>
    </div>
    <div id={id + '-detail'} hidden={!detail} className="min-w-0 p-(--layout-lg)">
      {detail === 'Variables' && <Variables names={variables} />}
      {detail === 'Script' && name && <Script name={name} />}
    </div>
  </>;
  return <article id={id} data-example={title} data-component={name} data-roles={variables.join(' ')}
    className="min-w-0 border-b border-edge py-(--layout-xxl)">
    <div className="flex flex-wrap items-center gap-(--layout-sm)">
      <h3 className="type-subhead emphasis-heading"><a href={'#' + id} className="hover:text-accent-ink">{title}</a></h3>
      {!variants && actions}
    </div>
    <p className="mb-(--layout-lg) mt-(--layout-xs) text-dialog-hint">{summary}</p>
    <div className="min-w-0 border border-edge bg-panel">
      {variants ? <Tabs label={title + ' variants'} choices={variants.choices} selected={variants.selected}
        onSelect={value => { setDetail(undefined); variants.onSelect(value); }}
        className="space-y-0" bar={{ actions,
          className: 'flex flex-wrap items-stretch border-b border-edge [&>[role=tablist]]:flex-auto [&>[role=tablist]]:flex-wrap',
          tabClassName: 'min-h-(--height-lg) min-w-11 px-(--layout-xs) emphasis-strong sm:min-w-16 sm:px-(--layout-md)' }}>
        {preview}
      </Tabs> : preview}
    </div>
  </article>;
}

const files = import.meta.glob<string>(['../components/*/*.tsx', '!../components/*/*.{test,example}.tsx'], { query: '?raw', import: 'default' });

function Script({ name }: { name: string }) {
  const [text, setText] = useState<string>();
  useLayoutEffect(() => {
    let current = true;
    void files[`../components/${name}/${name}.tsx`]().then(code => { if (current) setText(code); }, () => { if (current) setText(''); });
    return () => { current = false; };
  }, [name]);
  if (text === undefined) return <p role="status">Loading script…</p>;
  if (!text) return <p role="alert">Could not load this script.</p>;
  return <div>
    <div className="flex items-center justify-between gap-(--layout-sm) pb-(--layout-sm)">
      <code className="min-w-0 break-all emphasis-strong">src/components/{name}/{name}.tsx</code>
      <Button size="sm" className={copySize} label={'Copy ' + name + ' script'} copy={text} />
    </div>
    <div className="max-h-[60dvh] overflow-auto border border-edge bg-code">
      <SyntaxCodeBlock language="tsx" value={text} startLine={1} compact={false} bare frameless />
    </div>
  </div>;
}
