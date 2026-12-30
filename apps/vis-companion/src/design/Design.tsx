import { useLayoutEffect, useRef, useState, type ComponentType } from 'react';
import { SidebarIcon } from '../components/icons';
import { Button } from '../components/ui/button';
import { iconSize } from '../components/ui/classes';
import { SearchInput } from '../components/ui/search-input';
import { Select } from '../components/ui/select';
import { THEMES, type ThemeChoice } from '../lib/themes.generated';
import { Controls } from './Controls';
import { Screens } from './Screens';
import { AttachedControls, Directory, Foundations } from './Foundations';
import { Surfaces } from './Surfaces';

const themes = THEMES.map(theme => ({ value: theme.id, label: theme.label }));
const custom = import.meta.glob<ComponentType>('./*.example.tsx', { eager: true, import: 'default' });

type Entry = { id: string; label: string; group: string; keywords: string };

function Navigation({ entries, current, close }: { entries: Entry[]; current: string; close: () => void }) {
  const [query, setQuery] = useState('');
  const filtered = entries.filter(entry => entry.keywords.includes(query.trim().toLowerCase()));
  const active = useRef<HTMLAnchorElement>(null);
  useLayoutEffect(() => {
    active.current?.scrollIntoView({ block: 'nearest' });
  }, [current]);
  return <>
    <SearchInput placeholder="Find a component" aria-label="Find a component" value={query} onClear={() => setQuery('')}
      onChange={event => setQuery(event.target.value)} />
    <nav aria-label="Design sections" className="min-h-0 flex-1 overflow-auto pb-(--layout-hero)">
      {!filtered.length && <p className="p-(--layout-md) text-dialog-hint">No matching sections</p>}
      {filtered.map(({ group, label, id }, index) => <div key={id}>
        {group !== filtered[index - 1]?.group && (
          <h2 className="border-y border-edge text-accent-ink px-(--layout-lg) py-(--layout-sm) type-control-detail emphasis-strong"
            style={{
              borderTopColor: 'var(--color-edge-strong)',
              backgroundColor: 'color-mix(in oklab, var(--color-accent-surface), var(--color-accent-ink) 8%)',
            }}>{group}</h2>
        )}
        <a href={'#' + id} ref={current === id ? active : undefined} onClick={close}
          aria-current={current === id ? 'location' : undefined}
          className="flex min-h-(--vis-row-height) items-center px-(--layout-lg) hover:bg-hover aria-[current=location]:bg-accent aria-[current=location]:text-accent-foreground">
          {label}
        </a>
      </div>)}
    </nav>
  </>;
}

export function Design({ initial }: { initial: ThemeChoice }) {
  const [theme, setTheme] = useState(initial.id);
  const [expanded, setExpanded] = useState(false);
  const [entries, setEntries] = useState<Entry[]>([]);
  const [current, setCurrent] = useState('');
  const main = useRef<HTMLElement>(null);

  useLayoutEffect(() => {
    document.documentElement.dataset.theme = theme;
    document.documentElement.dataset.style = theme.startsWith('modern-') ? 'modern' : 'classic';
    const url = new URL(location.href);
    url.searchParams.set('theme', theme);
    history.replaceState(null, '', url);
  }, [theme]);

  useLayoutEffect(() => {
    const node = main.current!;
    const items = [...node.querySelectorAll<HTMLElement>('[data-example]')];
    setEntries(items.map(({ id, dataset, parentElement }) => ({
      id, label: dataset.example!, group: parentElement!.dataset.group!,
      keywords: [id, dataset.example, dataset.files, dataset.roles, dataset.states].join(' ').toLowerCase(),
    })));
    const track = () => {
      const start = node.getBoundingClientRect().top + 40;
      const item = items.find(item => item.getBoundingClientRect().bottom > start);
      if (item) setCurrent(item.id);
    };
    node.addEventListener('scroll', track);
    const reveal = () => {
      const item = items.find(item => '#' + item.id === location.hash);
      if (item instanceof HTMLDetailsElement) item.open = true;
      item?.scrollIntoView();
      track();
    };
    window.addEventListener('hashchange', reveal);
    reveal();
    document.body.dataset.designReady = 'true';
    return () => {
      node.removeEventListener('scroll', track);
      window.removeEventListener('hashchange', reveal);
    };
  }, []);

  return <div className="fixed inset-0 flex flex-col bg-ink face-app type-control-detail text-white"
    onKeyDown={event => { if (event.key === 'Escape') setExpanded(false); }}>
    <header className="flex shrink-0 items-center gap-(--layout-md) border-b border-edge edge-start edge-end py-(--layout-md)">
      <Button variant="ghost" size="icon" aria-label="Design navigation" aria-expanded={expanded}
        className="md:hidden" onClick={() => setExpanded(!expanded)}><SidebarIcon className={iconSize.action} /></Button>
      <img className="hidden size-(--layout-xxl) sm:block" src="/vis-logo.png" alt="Vis" />
      <h1 className="mr-auto type-control-title emphasis-heading">Design system</h1>
      <div className="w-44 max-w-1/2"><Select aria-label="Theme" value={theme} options={themes} onValueChange={setTheme} /></div>
    </header>
    <div className="relative flex min-h-0 flex-1">
      <aside className={(expanded ? 'flex' : 'hidden') + ' absolute inset-0 z-10 flex-col border-r border-edge bg-ink md:static md:flex md:w-60 md:shrink-0'}>
        <Navigation entries={entries} current={current} close={() => setExpanded(false)} />
      </aside>
      <main ref={main} className="min-w-0 flex-1 overflow-auto">
        <div className="mx-auto max-w-5xl px-(--layout-lg) pb-(--layout-hero) sm:px-(--layout-action)">
          <section data-group="Foundations"><Foundations /></section>
          <section data-group="Controls"><Controls /><AttachedControls /></section>
          <section data-group="Display and feedback"><Surfaces /></section>
          <section data-group="Workspace">
            {Object.entries(custom).map(([path, Demo]) => <Demo key={path} />)}
            <Directory />
          </section>
          <Screens theme={theme} />
        </div>
      </main>
    </div>
  </div>;
}
