import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { createRoot } from 'react-dom/client';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { normalizeThemePref } from '@/lib/storage';
import { followSystemTheme, paintThemePref } from '@/lib/theme';
import { DesignLayout, type Entry } from './DesignLayout';
import { commandId, exportId, heading, jump, methodId, overview, routeId, scopeLabel, section, title, type Catalog } from './SdkCatalog';
import { CommandView, Overview, Permissions } from './SdkFlow';
import { ExportView, MethodView, RouteView } from './SdkReference';
import { SessionIndex, SessionView } from './SdkSession';

const db: Catalog = JSON.parse(document.getElementById('catalog')!.textContent!);
const httpIndex = 'http/index';
type Mode = 'SDK' | 'HTTP';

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
  add(overview, 'One plugin action', 'Plugin API', <Overview db={db} />,
    [db.example.id, db.example.kind, db.example.id + '.' + db.example.kind], languages);
  add('flows/network', 'Network permissions', 'Plugin API', <Permissions db={db} />, ['grant', 'bearer', 'endpoint']);
  add('flows/reference', 'Language support', 'Plugin API', <LanguageSupport />, ['languages', 'methods', 'exports'], languages);
  add('session/index', 'Shared calls', 'Session API', <SessionIndex db={db} />, ['project', 'tools'], languages);
  for (const call of db.session.calls) {
    add('session/' + call.name, call.name, 'Session API', <SessionView db={db} call={call} />,
      [call.tag, db.session.alias + '.' + call.name, db.session.alias + '/' + call.name, ...call.params.map(param => param.name)], languages);
  }
  for (const name of db.commands) add(commandId(name), name, 'Plugin commands', <CommandView db={db} operation={name} />);
  for (const item of db.exports) add(exportId(item.id), item.id, 'TypeScript exports', <ExportView db={db} item={item} />, [item.path]);
  for (const item of [...db.methods].sort((a, b) => a.scope.localeCompare(b.scope))) {
    add(methodId(item.id), item.id, 'SDK methods / ' + scopeLabel(item), <MethodView db={db} item={item} />, item.params);
  }
  return pages;
}

function LanguageSupport() {
  return <>
    <h2 className={heading}>Language support</h2>
    <p>Define one plugin action. A session invokes the declared tool, and a React panel dispatches the same action.</p>
    <section className={section}>
      <h3 className="emphasis-heading">{title(db.runtime)}</h3>
      <p>Use named arguments and await a session tool. A trusted host can also use the SDK client.</p>
      <a className={jump} href={'#' + methodId(db.methods[0].id)}>Browse {db.methods.length} SDK methods</a>
    </section>
    {db.pins.map(pin => <section key={pin.name} className={section}>
      <h3 className="emphasis-heading">{title(pin.name)}</h3>
      <p>Call the same tools with namespaced symbols. Dereference a call with <code>@</code> to read its result.</p>
      <a className={jump} href="#session/index">Browse shared session calls</a>
    </section>)}
    <section className={section}>
      <h3 className="emphasis-heading">TypeScript</h3>
      <p>Build a React panel and its server or worker. The frame receives state and dispatch from Companion.
        A trusted host can use the typed gateway client separately.</p>
      <a className={jump} href={'#' + exportId(db.exports[0].id)}>Browse {db.exports.length} TypeScript exports</a>
    </section>
    <a className={jump} href={'#' + overview}>Compare one plugin action</a>
  </>;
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
    <p>Protocol {db.protocol} · The gateway exposes {db.routes.length} HTTP routes to SDK clients. Select a section or search for a method, path or wire type.</p>
    <p>The Rust gateway uses generated route definitions. The typed TypeScript client covers {db.routes.filter(r => r.ts).length} JSON calls.
      The {title(db.runtime)} client exposes {db.routes.filter(r => r.client).length} low-level calls and {db.methods.length} SDK operations.</p>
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
      <a className={jump} href="#flows/reference">See SDK language support</a>
    </section>
  </>;
}

const sdk = directory('SDK');
const http = directory('HTTP');
const entries = {
  SDK: [...sdk.values()].map(item => item.entry),
  HTTP: [...http.values()].map(item => item.entry),
};
const current = () => {
  const id = location.hash.slice(1);
  return http.get(id) ?? sdk.get(id) ?? sdk.get(overview)!;
};
const theme = normalizeThemePref(new URLSearchParams(location.search).get('theme'));

function SdkMap() {
  const [page, setPage] = useState(current);
  const isSdk = page.mode === 'SDK';
  const main = useRef<HTMLElement>(null);
  useLayoutEffect(() => {
    const change = () => setPage(current());
    window.addEventListener('hashchange', change);
    return () => window.removeEventListener('hashchange', change);
  }, []);
  useLayoutEffect(() => {
    main.current!.scrollTop = 0;
    document.title = page.entry.label + ' · Vis ' + page.mode;
  }, [page]);
  return <DesignLayout title={isSdk ? 'SDK map' : 'HTTP map'} logo={db.logo} initial={theme}
    navigation={page.mode + ' navigation'} sections={page.mode + ' sections'}
    search={isSdk ? 'Find an API' : 'Find an HTTP route'} entries={entries[page.mode]} current={page.entry.id} main={main}>
    <div className="sticky top-0 flex items-center gap-(--layout-lg) border-b border-edge bg-ink py-(--layout-md)">
      <ToggleGroup type="single" variant="segments" aria-label="Reference" value={page.mode}
        onValueChange={value => { if (value) location.hash = value === 'HTTP' ? httpIndex : overview; }}>
        <ToggleGroupItem value="SDK">SDK</ToggleGroupItem>
        <ToggleGroupItem value="HTTP">HTTP</ToggleGroupItem>
      </ToggleGroup>
      <span className="text-dialog-hint">{isSdk ? 'Plugins and tools' : 'Gateway routes'}</span>
    </div>
    <article key={page.entry.id} className="min-w-0 space-y-(--layout-lg) wrap-anywhere py-(--layout-xxl) type-body">
      {page.body}
    </article>
  </DesignLayout>;
}

paintThemePref(theme);
followSystemTheme();
createRoot(document.getElementById('root')!).render(<SdkMap />);
