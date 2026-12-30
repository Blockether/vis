import { useLayoutEffect, useState, type ReactNode } from 'react';
import { CopyButton } from '../components/ui/copy-button';
import { componentRoles, source } from './tokens';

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
        <CopyButton size="sm" label={'Copy ' + name} value={'var(' + name + ')'} />
      </dt>
      <dd className="max-w-full break-all text-dialog-hint">{values[index]}</dd>
    </div>)}
  </dl>;
}

export function Row({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div className="grid w-full min-w-0 items-center gap-x-(--layout-lg) gap-y-(--layout-sm) @md/preview:grid-cols-[8rem_minmax(0,1fr)]">
      <span data-variant-label className="type-control-detail emphasis-strong wrap-anywhere">{label}</span>
      <div className="flex min-w-0 flex-wrap items-center gap-(--layout-md)">{children}</div>
    </div>
  );
}

export function Example({ id, title, summary, children, files = [], variables = componentRoles(files) }: {
  id: string; title: string; summary: string; children: ReactNode; files?: string[]; variables?: string[];
}) {
  const [expanded, setExpanded] = useState(false);
  return <article id={id} data-example={title} data-files={files.join(' ')} data-roles={variables.join(' ')}
    className="min-w-0 border-b border-edge py-(--layout-xxl)">
    <h3 className="type-band emphasis-heading"><a href={'#' + id} className="hover:text-accent-ink">{title}</a></h3>
    <p className="mb-(--layout-lg) mt-(--layout-xs) text-dialog-hint">{summary}</p>
    <div data-preview className="@container/preview flex min-w-0 flex-wrap items-center gap-(--layout-lg) border border-edge bg-panel p-(--layout-lg)">
      {children}
    </div>
    {!!(files.length || variables.length) && <details className="mt-(--layout-sm)" onToggle={event => setExpanded(event.currentTarget.open)}>
      <summary className="cursor-pointer py-(--layout-xs) text-dialog-hint hover:text-white">
        {variables.length} variables{files.length > 0 && ' · Source'}
      </summary>
      {expanded && <>
        {files.map(file => <details className="my-(--layout-sm)" key={file}>
          <summary className="cursor-pointer break-all"><code>src/components/ui/{file}.tsx</code></summary>
          <pre className="max-h-96 overflow-auto bg-panel p-(--layout-md)">{source(file)}</pre>
        </details>)}
        <Variables names={variables} />
      </>}
    </details>}
  </article>;
}
