import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { createRoot } from 'react-dom/client';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { normalizeThemePref } from '@/lib/storage';
import { followSystemTheme, paintThemePref } from '@/lib/theme';
import { DesignLayout, type Entry } from './DesignLayout';
import { commandId, exportId, heading, jump, methodId, overview, readExample, readLabel, routeId, section, title, writeLabel, type Catalog } from './SdkCatalog';
import { CommandView, Overview, Permissions, ReadExample } from './SdkFlow';
import { ExportView, MethodView, RouteView } from './SdkReference';
import { SessionIndex, SessionView } from './SdkSession';
import '../index.css';

const db: Catalog = JSON.parse(document.getElementById('catalog')!.textContent!);
const httpIndex = 'http/index';
type Mode = 'Plugin API' | 'HTTP';

function directory(mode: Mode) {
  const pages = new Map<string, { entry: Entry; body: ReactNode; mode: Mode }>();
  const languages = [db.runtime, ...db.pins.flatMap(pin => [pin.name, pin.alias]), 'typescript'];
  function add(id: string, label: string, group: string, body: ReactNode, terms: (string | undefined)[] = [], topics: string[] = []) {
    const keywords = [label, group, ...terms, ...topics].join(' ').toLowerCase();
    pages.set(id, { entry: { id, label, group, keywords, topics }, mode, body });
  }
  if (mode === 'HTTP') {
    add(httpIndex, 'Gateway routes', 'HTTP reference', <HttpIndex />, ['contract', 'schema', 'protocol']);
    for (const route of [...db.routes].sort((a, b) => a.section.localeCompare(b.section))) {
      add(routeId(route.id), route.id, route.section, <RouteView db={db} item={route} />,
        [route.tag, route.response, route.summary, route.security, route.client, route.request_schema, route.response_schema, route.ts?.body, route.ts?.response]);
    }
    return pages;
  }
  const example = title(db.example.id) + ' example';
  add(overview, writeLabel(db), example, <Overview db={db} />,
    [db.example.id + '/' + db.example.kind, 'action', 'dispatch', 'write'], languages);
  add(readExample, readLabel(db), example, <ReadExample db={db} />, [db.example.id + '/read', 'revision', 'state'], languages);
  add('flows/network', 'Network permissions', 'Plugin commands', <Permissions db={db} />, ['grant', 'bearer', 'endpoint']);
  for (const name of db.commands) add(commandId(name), name, 'Plugin commands', <CommandView db={db} operation={name} />);
  for (const item of db.exports) add(exportId(item.id), item.id, 'TypeScript exports', <ExportView db={db} item={item} />, [item.path]);
  add('session/index', 'Shared calls', 'Project tools', <SessionIndex db={db} />, ['project', 'tools'], languages);
  for (const call of db.session.calls) {
    add('session/' + call.name, call.name, 'Project tools', <SessionView db={db} call={call} />,
      [call.tag, db.session.alias + '.' + call.name, db.session.alias + '/' + call.name, ...call.params.map(param => param.name)], languages);
  }
  for (const item of [...db.methods].sort((a, b) => a.id.localeCompare(b.id))) {
    const [object] = item.id.split('.');
    add(methodId(item.id), item.id, object, <MethodView db={db} item={item} />, [db.runtime, ...item.params]);
  }
  return pages;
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

const sdk = directory('Plugin API');
const http = directory('HTTP');
const entries = {
  'Plugin API': [...sdk.values()].map(item => item.entry),
  HTTP: [...http.values()].map(item => item.entry),
};
const current = () => {
  const id = location.hash.slice(1);
  return http.get(id) ?? sdk.get(id) ?? sdk.get(overview)!;
};
const theme = normalizeThemePref(new URLSearchParams(location.search).get('theme'));

function SdkMap() {
  const [page, setPage] = useState(current);
  const isSdk = page.mode === 'Plugin API';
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
  return <DesignLayout section="sdk" title="Vis Plugin SDK" logo={db.logo} initial={theme}
    navigation={page.mode + ' navigation'} sections={page.mode + ' sections'}
    search={isSdk ? 'Find an API' : 'Find an HTTP route'} entries={entries[page.mode]} current={page.entry.id} main={main}>
    <div className="sticky top-0 flex items-center gap-(--layout-lg) border-b border-edge bg-ink py-(--layout-md)">
      <ToggleGroup type="single" variant="segments" aria-label="Reference" value={page.mode}
        onValueChange={value => { if (value) location.hash = value === 'HTTP' ? httpIndex : overview; }}>
        <ToggleGroupItem value="Plugin API">Plugin API</ToggleGroupItem>
        <ToggleGroupItem value="HTTP">HTTP</ToggleGroupItem>
      </ToggleGroup>
    </div>
    <article key={page.entry.id} className="min-w-0 space-y-(--layout-lg) wrap-anywhere py-(--layout-xxl) type-body">
      {page.body}
    </article>
  </DesignLayout>;
}

paintThemePref(theme);
followSystemTheme();
createRoot(document.getElementById('root')!).render(<SdkMap />);
