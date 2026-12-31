import { useLayoutEffect, useRef, useState, type ReactNode, type RefObject } from 'react';
import { CodeIcon, PaletteIcon, PluginIcon, SidebarIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { paintThemePref } from '../lib/theme';
import { AppearancePickers } from '@/scenes/Settings/AppearancePickers';
import { manualHref } from './reference';
import references from './references.json';
import './reference.css';

type Reference = 'docs' | 'sdk' | 'design';

function ReferenceLinks({ section, theme }: { section: Reference; theme: string }) {
  return <div role="navigation" aria-label="Vis references" data-reference-links=""
    className="shrink-0 border-b border-edge py-(--layout-xs)">
    {references.map(({ id, path, title }) => {
      const href = id === 'docs' && section === 'docs' ? './'
        : id === 'docs' ? manualHref('') : location.protocol === 'file:' ? 'https://vis.blockether.com' + path : path;
      const Icon = id === 'sdk' ? CodeIcon : PaletteIcon;
      return <a key={id} href={href + '?theme=' + encodeURIComponent(theme)}
        aria-current={section === id ? 'page' : undefined}
        className="flex min-h-(--height-lg) items-center gap-(--layout-md) px-(--layout-lg) emphasis-heading hover:bg-hover aria-[current=page]:bg-hover aria-[current=page]:text-accent-ink">
        {id === 'docs' ? <PluginIcon name="book" className={iconSize.row} /> : <Icon className={iconSize.row} />}
        {title}
      </a>;
    })}
  </div>;
}

export type Entry = { href?: string; id: string; label: string; group: string; keywords: string; topics?: string[] };

function Navigation({ entries, current, close, search, sections, searchControl }: { searchControl?: ReactNode; entries: Entry[]; current: string; close: () => void; search: string; sections: string }) {
  const [query, setQuery] = useState('');
  const term = query.trim().toLowerCase();
  const terms = term.split(/\s+/);
  const topic = entries.filter(entry => entry.topics?.includes(term));
  const filtered = topic.length ? topic : entries.filter(entry => entry.topics
    ? terms.every(word => entry.keywords.includes(word))
    : entry.keywords.includes(term));
  const active = useRef<HTMLAnchorElement>(null);
  useLayoutEffect(() => {
    active.current?.scrollIntoView({ block: 'nearest' });
  }, [current]);
  return <>
    {searchControl ?? <SearchInput placeholder={search} aria-label={search} value={query} onClear={() => setQuery('')}
      onChange={event => setQuery(event.target.value)} />}
    <nav aria-label={sections} className="min-h-0 flex-1 overflow-auto pb-(--layout-hero)">
      {!filtered.length && <p className="p-(--layout-md) text-dialog-hint">No matching sections</p>}
      {filtered.map(({ group, label, id, href }, index) => <div key={id}>
        {group !== filtered[index - 1]?.group && (
          <h2 className="border-y border-edge px-(--layout-lg) py-(--layout-sm) type-ui emphasis-strong"
            style={{
              borderTopColor: 'var(--color-edge-strong)',
              backgroundColor: 'color-mix(in oklab, var(--color-ink), var(--color-fg) 6%)',
              color: 'color-mix(in oklab, var(--color-ink), var(--color-fg) 80%)',
            }}>{group}</h2>
        )}
        <a href={href ?? '#' + id} ref={current === id ? active : undefined} onClick={close}
          aria-current={current === id ? 'location' : undefined}
          className="flex min-h-(--height-lg) items-center wrap-anywhere px-(--layout-lg) hover:bg-hover aria-[current=location]:bg-accent aria-[current=location]:text-accent-foreground">
          {label}
        </a>
      </div>)}
    </nav>
  </>;
}

type LayoutProps = {
  section: Reference;
  searchControl?: ReactNode;
  title: string;
  logo: string;
  initial: string;
  navigation: string;
  sections: string;
  search: string;
  entries: Entry[];
  current: string;
  main: RefObject<HTMLElement | null>;
  children: ReactNode;
};

/** Reference pages share the gallery header, search, theme and mobile navigation. */
export function DesignLayout({ section, searchControl, title, logo, initial, navigation, sections, search, entries, current, main, children }: LayoutProps) {
  const [theme, setTheme] = useState(initial);
  const [expanded, setExpanded] = useState(false);

  useLayoutEffect(() => {
    paintThemePref(theme);
    if (location.protocol === 'file:') return;
    const url = new URL(location.href);
    url.searchParams.set('theme', theme);
    if (section === 'docs') {
      try { sessionStorage.setItem('vis.reference.theme', theme); } catch { /* Storage is optional. */ }
    }
    history.replaceState(null, '', url);
  }, [theme, section]);

  return <div data-reference-layout={section} className="fixed inset-0 flex flex-col bg-ink face-app type-ui text-white"
    onKeyDown={event => { if (event.key === 'Escape') setExpanded(false); }}>
    <header className="flex shrink-0 items-center gap-(--layout-sm) sm:gap-(--layout-md) border-b border-edge edge-start edge-end py-(--layout-md)">
      <Button variant="ghost" size="icon" aria-label={navigation} aria-expanded={expanded}
        className="md:hidden" onClick={() => setExpanded(!expanded)}><SidebarIcon className={iconSize.action} /></Button>
      <img className="hidden size-(--layout-xxl) sm:block" src={logo} alt="Vis" />
      <h1 className="mr-auto min-w-0 truncate type-title emphasis-heading max-[365px]:sr-only">{title}</h1>
      <div className="ml-auto flex min-w-0 items-center justify-end gap-(--layout-lg) [&>.picker-height]:min-w-0 [&>.picker-height]:w-36 sm:[&>.picker-height]:w-(--layout-settings-picker-width)">
        <AppearancePickers theme={theme} onTheme={setTheme} />
      </div>
    </header>
    <div className="relative flex min-h-0 flex-1">
      <aside className={(expanded ? 'flex' : 'hidden') + ' absolute inset-0 z-10 flex-col border-r border-edge bg-ink md:static md:flex md:w-60 md:shrink-0'}>
        <ReferenceLinks section={section} theme={theme} />
        <Navigation key={sections} searchControl={searchControl} search={search} sections={sections} entries={entries} current={current} close={() => setExpanded(false)} />
      </aside>
      <main ref={main} className="min-w-0 flex-1 overflow-auto">
        <div className="mx-auto max-w-5xl px-(--layout-lg) pb-(--layout-hero) sm:px-(--layout-action)">
          {children}
        </div>
      </main>
    </div>
  </div>;
}
