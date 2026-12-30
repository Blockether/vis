import { useLayoutEffect, useState, type ReactNode } from 'react';
import { SyntaxCodeBlock } from '../components/CodeBlock';
import { CodeIcon, ViewOptionsIcon } from '../components/icons';
import { iconSize } from '../components/ui/classes';
import { ButtonBase } from '../components/ui/button';
import { Tabs } from '../components/ui/tabs';
import { CopyButton } from '../components/ui/copy-button';
import { componentRoles, source } from './tokens';

const copySize = 'size-(--vis-icon-chip) [&_svg]:size-(--vis-icon-chip)';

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
  return <dl className="w-full divide-y divide-edge type-control-detail">
    {names.map((name, index) => <div key={name} data-variable={name} className="flex flex-wrap items-center justify-between gap-(--layout-sm) py-(--layout-sm)">
      <dt className="flex min-w-0 items-center gap-(--layout-sm)">
        {name.startsWith('--vis-color-') && <span className="size-(--vis-icon-action) shrink-0 border border-edge" style={{ backgroundColor: 'var(' + name + ')' }} />}
        <code className="break-all">{name}</code>
        <CopyButton size="sm" className={copySize} label={'Copy ' + name} value={'var(' + name + ')'} />
      </dt>
      <dd className="max-w-full break-all text-dialog-hint">{values[index]}</dd>
    </div>)}
  </dl>;
}

export function Row({ label, children, compact }: { label: string; children: ReactNode; compact?: boolean }) {
  return (
    <div className={'grid w-full min-w-0 items-center gap-x-(--layout-lg) gap-y-(--layout-sm) ' +
      (compact ? 'grid-cols-[8rem_minmax(0,1fr)]' : '@md/preview:grid-cols-[8rem_minmax(0,1fr)]')}>
      <span data-variant-label className="type-control-detail emphasis-strong wrap-anywhere">{label}</span>
      <div className="flex min-w-0 flex-wrap items-center gap-(--layout-md)">{children}</div>
    </div>
  );
}

type Variants = {
  choices: readonly { id: string; label: string }[];
  selected: string;
  onSelect: (id: string) => void;
};

export function Example({ id, title, summary, children, files = [], variables = componentRoles(files), variants }: {
  id: string; title: string; summary: string; children: ReactNode; files?: string[]; variables?: string[];
  variants?: Variants;
}) {
  const [detail, setDetail] = useState<'Variables' | 'Script'>();
  function action(name: 'Variables' | 'Script') {
    const Icon = name === 'Variables' ? ViewOptionsIcon : CodeIcon;
    return <ButtonBase type="button" aria-label={name} title={name} aria-pressed={detail === name}
      aria-controls={id + '-detail'} onClick={() => setDetail(detail === name ? undefined : name)}
      className="app-focus-ring inline-flex h-(--vis-touch-target) px-(--layout-xs) sm:px-(--layout-sm) items-center justify-center gap-(--layout-xs) type-control-detail emphasis-strong text-dialog-hint hover:text-accent-ink aria-pressed:text-accent-ink mouse:h-(--vis-control-height)">
      <Icon className={iconSize.mark} />{name}
    </ButtonBase>;
  }
  const actions = (variables.length > 0 || files.length > 0) && (
    <div className="ml-auto flex shrink-0 items-center">
      {variables.length > 0 && action('Variables')}
      {variables.length > 0 && files.length > 0 &&
        <span role="separator" aria-orientation="vertical" className="h-(--vis-icon-row) border-l border-edge-strong" />}
      {files.length > 0 && action('Script')}
    </div>
  );
  const preview = <>
    <div hidden={!!detail}>
      <div data-preview className={'@container/preview flex min-w-0 flex-wrap items-center gap-(--layout-lg) p-(--layout-lg)' +
        (variants ? ' min-h-40 justify-center' : '')}>
        {children}
      </div>
    </div>
    <div id={id + '-detail'} hidden={!detail} className="min-w-0 p-(--layout-lg)">
      {detail === 'Variables' && <Variables names={variables} />}
      {detail === 'Script' && files.map(file => <div key={file} className="mb-(--layout-md) last:mb-0">
        <div className="flex items-center justify-between gap-(--layout-sm) pb-(--layout-sm)">
          <code className="min-w-0 break-all emphasis-strong">src/components/ui/{file}.tsx</code>
          <CopyButton size="sm" className={copySize} label={'Copy ' + file + ' script'} value={source(file)} />
        </div>
        <div className="max-h-[60dvh] overflow-auto border border-edge bg-code">
          <SyntaxCodeBlock language="tsx" value={source(file)} startLine={1} compact={false} bare frameless />
        </div>
      </div>)}
    </div>
  </>;
  return <article id={id} data-example={title} data-files={files.join(' ')} data-roles={variables.join(' ')}
    className="min-w-0 border-b border-edge py-(--layout-xxl)">
    <div className="flex flex-wrap items-center gap-(--layout-sm)">
      <h3 className="type-band emphasis-heading"><a href={'#' + id} className="hover:text-accent-ink">{title}</a></h3>
      {!variants && actions}
    </div>
    <p className="mb-(--layout-lg) mt-(--layout-xs) text-dialog-hint">{summary}</p>
    <div className="min-w-0 border border-edge bg-panel">
      {variants ? <Tabs label={title + ' variants'} choices={variants.choices} selected={variants.selected}
        onSelect={value => { setDetail(undefined); variants.onSelect(value); }}
        className="space-y-0" bar={{ actions, className: 'flex flex-wrap items-stretch border-b border-edge [&>[role=tablist]]:flex-auto',
          tabClassName: 'min-h-(--vis-touch-target) min-w-11 px-(--layout-xs) emphasis-strong sm:min-w-16 sm:px-(--layout-md) mouse:min-h-(--vis-control-height)' }}>
        {preview}
      </Tabs> : preview}
    </div>
  </article>;
}
