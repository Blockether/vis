import { useLayoutEffect, useRef, useState } from 'react';
import { createRoot } from 'react-dom/client';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { normalizeThemePref } from '@/lib/storage';
import { followSystemTheme, paintThemePref } from '@/lib/theme';
import { DesignLayout } from './DesignLayout';
import { heading, jump, overview, routeId, section, title, type Catalog } from './SdkCatalog';
import { directory, httpIndex, type Page } from './sdkDirectory';
import { CommandView, Overview, Permissions, ReadExample } from './SdkFlow';
import { ExportView, MethodView, RouteView } from './SdkReference';
import { SessionIndex, SessionView } from './SdkSession';
import '../index.css';

const db: Catalog = JSON.parse(document.getElementById('catalog')!.textContent!);
function renderPage(body: Page) {
  switch (body.kind) {
    case 'http': return <HttpIndex />;
    case 'route': return <RouteView db={db} item={body.item} />;
    case 'overview': return <Overview db={db} />;
    case 'read': return <ReadExample db={db} />;
    case 'network': return <Permissions db={db} />;
    case 'command': return <CommandView db={db} operation={body.item} />;
    case 'export': return <ExportView db={db} item={body.item} />;
    case 'sessions': return <SessionIndex db={db} />;
    case 'session': return <SessionView db={db} call={body.item} />;
    case 'method': return <MethodView db={db} item={body.item} />;
  }
}

function HttpIndex() {
  const groups = new Map<string, typeof db.routes>();
  for (const route of db.routes) {
    const items = groups.get(route.section) ?? [];
    items.push(route);
    groups.set(route.section, items);
  }
  return <>
    <h2 className={heading}>HTTP reference</h2>
    <p>Protocol {db.protocol} · The gateway exposes {db.routes.length} HTTP routes to clients. Select a section or search for a method, path or wire type.</p>
    <p>The Rust gateway uses generated route definitions. The typed TypeScript client covers {db.routes.filter(r => r.ts).length} JSON calls.
      The {title(db.runtime)} client exposes {db.routes.filter(r => r.client).length} low-level calls and {db.methods.length} Plugin API operations.</p>
    <section className={section}>
      <h3 className="emphasis-heading">Gateway routes</h3>
      <div className="grid gap-x-(--layout-lg) sm:grid-cols-2 lg:grid-cols-3">
        {[...groups].sort(([a], [b]) => a.localeCompare(b)).map(([name, routes]) =>
          <a key={name} className={jump} href={'#' + routeId(routes[0].id)}>{name} ({routes.length})</a>)}
      </div>
    </section>
    <section className={section}>
      <h3 className="emphasis-heading">Source files</h3>
      <ul className="space-y-(--layout-xs)">
        <li><code>contract/schema/gateway.json</code> · routes, schemas and permissions</li>
        <li><code>crates/wire/vis-contract/src/routes_gen.rs</code> · generated Rust routes</li>
      </ul>
      <a className={jump} href={'#' + overview}>Compare plugin calls</a>
    </section>
  </>;
}

const sdk = directory(db, 'Plugin API');
const http = directory(db, 'HTTP');
const entries = {
  'Plugin API': [...sdk.values()].map(item => item.entry),
  HTTP: [...http.values()].map(item => item.entry),
};
const sdkEntries = [...entries['Plugin API'], ...entries.HTTP];
const current = () => {
  const id = location.hash.slice(1);
  return http.get(id) ?? sdk.get(id) ?? sdk.get(overview)!;
};
const theme = normalizeThemePref(new URLSearchParams(location.search).get('theme'));

function SdkMap() {
  const [page, setPage] = useState(current);
  const main = useRef<HTMLElement>(null);
  useLayoutEffect(() => {
    const change = () => setPage(current());
    window.addEventListener('hashchange', change);
    return () => window.removeEventListener('hashchange', change);
  }, []);
  useLayoutEffect(() => {
    main.current!.scrollTop = 0;
    document.title = page.entry.label + ' · Vis Plugin SDK';
  }, [page]);
  return <DesignLayout section="sdk" logo={db.logo} initial={theme}
    navigation={page.mode + ' navigation'} sections={page.mode + ' sections'}
    entries={entries[page.mode]} sdkEntries={sdkEntries} current={page.entry.id} main={main}>
    <div className="sticky top-0 flex items-center gap-(--layout-lg) border-b border-edge bg-ink py-(--layout-md)">
      <ToggleGroup type="single" variant="segments" aria-label="Reference" value={page.mode}
        onValueChange={value => { if (value) location.hash = value === 'HTTP' ? httpIndex : overview; }}>
        <ToggleGroupItem value="Plugin API">Plugin API</ToggleGroupItem>
        <ToggleGroupItem value="HTTP">HTTP</ToggleGroupItem>
      </ToggleGroup>
    </div>
    <article key={page.entry.id} className="min-w-0 space-y-(--layout-lg) wrap-anywhere py-(--layout-xxl) type-body">
      {renderPage(page.body)}
    </article>
  </DesignLayout>;
}

paintThemePref(theme);
followSystemTheme();
createRoot(document.getElementById('root')!).render(<SdkMap />);
