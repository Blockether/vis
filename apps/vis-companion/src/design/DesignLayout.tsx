import { useLayoutEffect, useRef, useState, type ReactNode, type RefObject } from 'react';
import { CodeIcon, PaletteIcon, PluginIcon, SidebarIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { paintThemePref } from '../lib/theme';
import { AppearancePickers } from '@/scenes/Settings/AppearancePickers';
import { manualHref } from './reference';
import references from './references.json';
import { manualEntries, matches, pluginEntries, results, type Entry, type Reference } from './referenceSearch';
import { designEntries } from './designIndex';
import './reference.css';

export type { Entry } from './referenceSearch';

function ReferenceLinks({ section, theme }: { section: Reference; theme: string }) {
  return <div role="navigation" aria-label="Vis references" data-reference-links=""
    className="shrink-0 border-b border-edge py-(--layout-xs)">
    {references.map(({ id, path, title }) => {
      const href = id === 'docs' && section === 'docs' ? './'
        : id === 'docs' ? manualHref('') : location.protocol === 'file:' ? 'https://vis.blockether.com' + path : path;
      const Icon = id === 'sdk' ? CodeIcon : PaletteIcon;
      return <a key={id} href={href + '?theme=' + encodeURIComponent(theme)}
        aria-current={section === id ? 'page' : undefined}
        className="flex min-h-(--height-lg) items-center gap-(--layout-md) edge-start edge-end emphasis-heading hover:bg-hover aria-[current=page]:bg-hover aria-[current=page]:text-accent-ink">
        <span className="grid w-(--icon-action) place-items-center md:w-(--layout-xxl)">
          {id === 'docs' ? <PluginIcon name="book" className={iconSize.row} /> : <Icon className={iconSize.row} />}
        </span>
        {title}
      </a>;
    })}
  </div>;
}

type NavigationProps = Pick<LayoutProps, 'section' | 'entries' | 'current' | 'sections' | 'sdkEntries'> & {
  theme: string;
  close: () => void;
};

function Navigation({ section, theme, entries, current, close, sections, sdkEntries }: NavigationProps) {
  const [expandedGroups, setExpandedGroups] = useState<string[]>([]);
  const [query, setQuery] = useState('');
  const [design] = useState(designEntries);
  const [docs, setDocs] = useState<Entry[]>();
  const [sdk, setSdk] = useState(sdkEntries);
  const [errors, setErrors] = useState<string[]>([]);
  const started = useRef(false);
  const offline = location.protocol === 'file:';
  const term = query.trim().toLowerCase();
  const load = () => {
    if (offline || started.current) return;
    started.current = true;
    void manualEntries().then(setDocs, () => setErrors(previous => [...previous, 'Docs']));
    if (!sdk) void pluginEntries().then(setSdk, () => setErrors(previous => [...previous, 'Plugin SDK']));
  };
  const all = !term ? entries : offline ? matches(entries, term)
    : results({ design: section === 'design' ? entries : design, sdk, docs }, term, section, theme);
  const counts = new Map<string, number>();
  const filtered = !term || offline ? all : all.filter(entry => {
    const count = (counts.get(entry.group) ?? 0) + 1;
    counts.set(entry.group, count);
    return count <= 4 || expandedGroups.includes(entry.group);
  });
  const loading = term && !offline && ((!docs && !errors.includes('Docs')) || (!sdk && !errors.includes('Plugin SDK')));
  const list = useRef<HTMLElement>(null);
  const active = useRef<HTMLAnchorElement>(null);
  useLayoutEffect(() => {
    if (term) list.current!.scrollTop = 0;
    else active.current?.scrollIntoView({ block: 'nearest' });
  }, [current, term]);
  return <>
    <SearchInput placeholder={offline ? 'Search this page' : 'Search all sections'} aria-label={offline ? 'Search ' + sections : 'Search docs, SDK and design'}
      value={query} onClear={() => setQuery('')} clearOnEscape onFocus={load}
      onChange={event => { load(); setExpandedGroups([]); setQuery(event.target.value); }}
      onKeyDown={event => {
        if (!term) return;
        const first = list.current?.querySelector('a');
        if (event.key === 'Enter' && !event.nativeEvent.isComposing) first?.click();
        if (event.key === 'ArrowDown') { event.preventDefault(); first?.focus(); }
        if (event.key === 'Escape') event.stopPropagation();
      }} />
    <nav ref={list} aria-label={sections} className="min-h-0 flex-1 overflow-auto pb-(--layout-hero)">
      {term && errors.length > 0 && <p role="status" className="p-(--layout-md) text-dialog-hint">{errors.join(', ')} unavailable</p>}
      {loading && <p role="status" className="p-(--layout-md) text-dialog-hint">Searching…</p>}
      {!loading && !filtered.length && <p className="p-(--layout-md) text-dialog-hint">No matching sections</p>}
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
        {group !== filtered[index + 1]?.group && (counts.get(group) ?? 0) > 4 && !expandedGroups.includes(group) &&
          <Button variant="ghost" size="sm" onClick={() => setExpandedGroups([...expandedGroups, group])}>
            Show all {counts.get(group)} in {group}
          </Button>}
      </div>)}
    </nav>
  </>;
}

type LayoutProps = {
  section: Reference;
  sdkEntries?: Entry[];
  logo: string;
  initial: string;
  navigation: string;
  sections: string;
  entries: Entry[];
  current: string;
  main: RefObject<HTMLElement | null>;
  children: ReactNode;
};

/** Reference pages share the gallery header, search, theme and mobile navigation. */
export function DesignLayout({ section, sdkEntries, logo, initial, navigation, sections, entries, current, main, children }: LayoutProps) {
  const title = references.find(item => item.id === section)!.title;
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
    <header className="flex shrink-0 items-center gap-(--layout-md) border-b border-edge edge-start edge-end py-(--layout-md)">
      <Button variant="ghost" size="icon" aria-label={navigation} aria-expanded={expanded}
        className="md:hidden" onClick={() => setExpanded(!expanded)}><SidebarIcon className={iconSize.action} /></Button>
      <img className="hidden size-(--layout-xxl) md:block" src={logo} alt="Vis" />
      <h1 className="mr-auto min-w-0 truncate type-title emphasis-heading max-[365px]:sr-only">{title}</h1>
      <div className="ml-auto flex min-w-0 items-center justify-end gap-(--layout-lg) [&>.picker-height]:min-w-0 [&>.picker-height]:w-36 sm:[&>.picker-height]:w-(--layout-settings-picker-width)">
        <AppearancePickers theme={theme} onTheme={setTheme} />
      </div>
    </header>
    <div className="relative flex min-h-0 flex-1">
      <aside className={(expanded ? 'flex' : 'hidden') + ' absolute inset-0 z-10 flex-col border-r border-edge bg-ink md:static md:flex md:w-60 md:shrink-0'}>
        <ReferenceLinks section={section} theme={theme} />
        <Navigation key={sections} section={section} theme={theme} sdkEntries={sdkEntries} sections={sections} entries={entries} current={current} close={() => setExpanded(false)} />
      </aside>
      <main ref={main} className="min-w-0 flex-1 overflow-auto">
        <div className="mx-auto max-w-5xl px-(--layout-lg) pb-(--layout-hero) sm:px-(--layout-action)">
          {children}
        </div>
      </main>
    </div>
  </div>;
}
