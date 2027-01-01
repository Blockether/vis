import { useLayoutEffect, useRef, useState, useSyncExternalStore, type ReactNode } from 'react';
import { CodeIcon, PaletteIcon, PluginIcon, SidebarIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { useMediaMatch } from '@/lib/fit-rows';
import { iconSize } from '@/lib/ui/classes';
import { SearchInput, SearchTrigger } from '@/components/SearchInput/SearchInput';
import { AUTO_THEME_PREF } from '../lib/themes.generated';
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
        : id === 'docs' ? manualHref('') : globalThis.location?.protocol === 'file:' ? 'https://vis.blockether.com' + path : path;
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

type NavigationProps = Pick<ReferencePage, 'section' | 'entries' | 'current' | 'sections' | 'sdkEntries'> & {
  theme: string;
  close: () => void;
  open: () => void;
  compact: boolean;
};

function useNavigation({ section, theme, entries, current, close, sections, sdkEntries, open, compact }: NavigationProps) {
  const [expandedGroups, setExpandedGroups] = useState<string[]>([]);
  const [query, setQuery] = useState('');
  const [design] = useState(designEntries);
  const [docs, setDocs] = useState<Entry[]>();
  const [remoteSdk, setSdk] = useState<Entry[]>();
  const sdk = sdkEntries ?? remoteSdk;
  const [errors, setErrors] = useState<string[]>([]);
  const [started, start] = useState(false);
  const offline = globalThis.location?.protocol === 'file:';
  const term = query.trim().toLowerCase();
  const load = () => { if (!offline) start(true); };
  useLayoutEffect(() => {
    if (!started) return;
    let docsRevision = 0;
    let sdkRevision = 0;
    const refreshDocs = () => {
      const revision = ++docsRevision;
      void manualEntries().then(value => {
        if (revision !== docsRevision) return;
        setDocs(value);
        setErrors(previous => previous.filter(error => error !== 'Docs'));
      }, () => { if (revision === docsRevision) setErrors(previous => [...previous, 'Docs']); });
    };
    const refreshSdk = () => {
      const revision = ++sdkRevision;
      void pluginEntries().then(value => {
        if (revision !== sdkRevision) return;
        setSdk(value);
        setErrors(previous => previous.filter(error => error !== 'Plugin SDK'));
      }, () => { if (revision === sdkRevision) setErrors(previous => [...previous, 'Plugin SDK']); });
    };
    refreshDocs();
    refreshSdk();
    window.addEventListener('reference-docs', refreshDocs);
    window.addEventListener('reference-sdk', refreshSdk);
    return () => {
      docsRevision++;
      sdkRevision++;
      window.removeEventListener('reference-docs', refreshDocs);
      window.removeEventListener('reference-sdk', refreshSdk);
    };
  }, [started]);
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
  const field = useRef<HTMLInputElement>(null);
  const search = <SearchInput ref={field} placeholder={offline ? 'Search this page' : 'Search all sections'} aria-label={offline ? 'Search ' + sections : 'Search docs, SDK and design'}
      value={query} onClear={() => setQuery('')} clearOnEscape={!compact}
      onFocus={() => { load(); if (term && compact) open(); }}
      onChange={event => { load(); open(); setExpandedGroups([]); setQuery(event.target.value); }}
      onKeyDown={event => {
        if (!term) return;
        const first = list.current?.querySelector('a');
        if (event.key === 'Enter' && !event.nativeEvent.isComposing) first?.click();
        if (event.key === 'ArrowDown') { event.preventDefault(); first?.focus(); }
        if (event.key === 'Escape' && !compact) event.stopPropagation();
      }} />;
  const links = <nav ref={list} aria-label={sections} className="min-h-0 flex-1 overflow-auto pb-(--layout-hero)">
      {term && errors.length > 0 && <p role="status" className="p-(--layout-md) text-dialog-hint">{errors.join(', ')} unavailable</p>}
      {loading && <p role="status" className="p-(--layout-md) text-dialog-hint">Searching…</p>}
      {!loading && !filtered.length && <p className="p-(--layout-md) text-dialog-hint">No matching sections</p>}
      {filtered.map(({ group, label, id, href }, index) => <div key={id}>
        {group !== filtered[index - 1]?.group && (
          <h2 className="border-y border-edge px-(--layout-lg) py-(--layout-sm) type-ui emphasis-strong">{group}</h2>
        )}
        <a href={href ?? '#' + id} ref={current === id ? active : undefined} onClick={() => { if (compact) setQuery(''); close(); }}
          aria-current={current === id ? 'location' : undefined}
          className="flex min-h-(--height-lg) items-center wrap-anywhere px-(--layout-lg) hover:bg-hover aria-[current=location]:bg-accent aria-[current=location]:text-accent-foreground">
          {label}
        </a>
        {group !== filtered[index + 1]?.group && (counts.get(group) ?? 0) > 4 && !expandedGroups.includes(group) &&
          <Button variant="link" size="sm" className="min-h-(--height-sm) w-full px-(--layout-lg) type-compact-control" onClick={() => setExpandedGroups([...expandedGroups, group])}>
            Show all {counts.get(group)} in {group}
          </Button>}
      </div>)}
    </nav>;
  return { search, field, links, clear: () => setQuery('') };
}

export type ReferencePage = {
  section: Reference;
  sdkEntries?: Entry[];
  logo?: string;
  title?: string;
  navigation: string;
  sections: string;
  entries: Entry[];
  current: string;
  path: string;
  restore?: number;
  children: ReactNode;
};

// The HTML has one neutral set of controls. The head has already painted the reader's palette.
const subscribe = () => () => {};

/** Reference pages share the header, search, theme and mobile navigation. */
export function DesignLayout({ page, initial }: { page: ReferencePage; initial: string }) {
  const { section, navigation, children } = page;
  const main = useRef<HTMLElement>(null);
  const [examples, setExamples] = useState<Entry[]>([]);
  const [visible, setVisible] = useState('');
  const title = references.find(item => item.id === section)!.title;
  const [theme, setTheme] = useState(initial);
  const prerendered = useSyncExternalStore(subscribe, () => false, () => true);
  const controlsTheme = prerendered ? AUTO_THEME_PREF : theme;
  const [expanded, setExpanded] = useState(false);

  const compact = !useMediaMatch('(min-width: 48rem)');
  const [searchOpen, setSearchOpen] = useState(false);
  const trigger = useRef<HTMLButtonElement>(null);
  const close = () => { setExpanded(false); setSearchOpen(false); };
  if (!compact && (expanded || searchOpen)) close();
  const { search, field, links, clear } = useNavigation({
    ...page, theme, entries: section === 'design' ? examples : page.entries,
    current: section === 'design' ? visible : page.current,
    compact, open: () => setExpanded(compact), close,
  });

  useLayoutEffect(() => {
    if (compact && searchOpen) field.current?.focus();
  }, [compact, searchOpen, field]);
  const dismiss = () => {
    close();
    if (compact && searchOpen) {
      clear();
      trigger.current?.focus();
    }
  };
  const toggleNavigation = () => {
    clear();
    setSearchOpen(false);
    setExpanded(!expanded);
  };

  const [previous, setPrevious] = useState(page);
  if (previous !== page) {
    setPrevious(page);
    if (page.restore === undefined) { close(); clear(); }
  }

  useLayoutEffect(() => {
    const node = main.current!;
    const existing = node.closest('[data-prerendered]');
    if (existing) existing.removeAttribute('data-prerendered');
    else node.scrollTop = page.restore ?? 0;
    document.title = page.title ?? title;
    if (section !== 'design') return;
    const items = [...node.querySelectorAll<HTMLElement>('[data-group] > [data-example], [data-design-item]')];
    setExamples(items.map(({ id, dataset, parentElement }) => ({
      id: dataset.designItem ?? id, label: dataset.label ?? dataset.example!, group: parentElement!.dataset.group!,
      keywords: [dataset.designItem ?? id, dataset.label ?? dataset.example, dataset.roles].join(' ').toLowerCase(),
    })));
    const track = () => {
      const start = node.getBoundingClientRect().top + 40;
      const item = items.find(item => item.getBoundingClientRect().bottom > start);
      if (item) setVisible(item.dataset.designItem ?? item.id);
    };
    node.addEventListener('scroll', track);
    track();
    document.body.dataset.designReady = 'true';
    return () => {
      delete document.body.dataset.designReady;
      node.removeEventListener('scroll', track);
    };
  }, [page, section, title]);

  useLayoutEffect(() => {
    if (section === 'sdk') return;
    const node = main.current!;
    // Keep an anchor in place as earlier examples replace their placeholders.
    // Once the reader scrolls, never pull them back to the link.
    const pin = new ResizeObserver(() => align());
    const stop = () => pin.disconnect();
    function align() {
      const item = document.getElementById(location.hash.slice(1));
      if (item && node.contains(item)) {
        const delta = item.getBoundingClientRect().top - node.getBoundingClientRect().top;
        if (Math.abs(delta) >= 1) node.scrollTop += delta;
      }
    }
    const reveal = () => {
      stop();
      if (!location.hash) return;
      align();
      pin.observe(node.firstElementChild!);
    };
    if (page.restore === undefined) reveal();
    const events = ['wheel', 'touchstart', 'pointerdown', 'keydown'];
    for (const event of events) window.addEventListener(event, stop, { passive: true });
    window.addEventListener('hashchange', reveal);
    return () => {
      stop();
      for (const event of events) window.removeEventListener(event, stop);
      window.removeEventListener('hashchange', reveal);
    };
  }, [page, section]);

  useLayoutEffect(() => {
    paintThemePref(theme);
    if (globalThis.location?.protocol === 'file:') return;
    const url = new URL(location.href);
    url.searchParams.set('theme', theme);
    if (section === 'docs') {
      try { sessionStorage.setItem('vis.reference.theme', theme); } catch { /* Storage is optional. */ }
    }
    history.replaceState(null, '', url);
  }, [theme, section]);

  return <div data-reference-layout={section} className="fixed inset-0 flex flex-col bg-ink face-app type-ui text-white"
    onKeyDown={event => { if (event.key === 'Escape' && !event.nativeEvent.isComposing) dismiss(); }}>
    <header className="grid shrink-0 grid-cols-[minmax(0,1fr)_auto] items-center gap-x-(--layout-xs) border-b border-edge edge-start edge-end md:grid-cols-[1fr_min(52vw,44rem)_1fr] md:gap-x-(--layout-md)">
      <div className="flex min-w-0 items-center gap-(--layout-sm)">
        <Button variant="plain" size="icon" aria-label={navigation} aria-expanded={expanded}
          className="mr-(--layout-xs) md:hidden" onClick={toggleNavigation}><SidebarIcon className={iconSize.action} /></Button>
        <img className="size-(--layout-xl) shrink-0"
          src={page.logo ?? (import.meta.env.DEV ? '/vis-logo.png' : '/vis-cut-48.png')} alt="Vis" />
        <h1 className="mr-auto min-w-0 truncate type-title emphasis-heading">{title}</h1>
      </div>
      <div id="reference-search" data-closed={!searchOpen || undefined}
        className="col-span-full row-start-2 w-full min-w-0 md:col-span-1 md:col-start-2 md:row-start-1">{search}</div>
      <div className="ml-auto grid min-w-0 auto-cols-(--layout-touch-target) grid-flow-col place-items-center md:flex md:gap-(--layout-xxl) md:pr-(--layout-xs)">
        <div className="contents md:hidden"><SearchTrigger ref={trigger} iconOnly label="Search"
          aria-controls="reference-search" aria-expanded={searchOpen}
          onPress={() => searchOpen ? dismiss() : setSearchOpen(true)} /></div>
        <AppearancePickers prerendered={prerendered} theme={controlsTheme} onTheme={setTheme} />
      </div>
    </header>
    <div className="relative flex min-h-0 flex-1">
      <aside className={(expanded ? 'flex' : 'hidden') + ' absolute inset-0 z-10 flex-col border-r border-edge bg-ink md:static md:flex md:w-60 md:shrink-0'}>
        <ReferenceLinks section={section} theme={controlsTheme} />
        {links}
      </aside>
      <main ref={main} className="min-w-0 flex-1 overflow-auto">
        <div className="mx-auto max-w-5xl px-(--layout-lg) pb-(--layout-hero) sm:px-(--layout-action)">
          {children}
        </div>
      </main>
    </div>
  </div>;
}
