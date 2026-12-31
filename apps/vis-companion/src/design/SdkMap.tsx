import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { heading, jump, overview, routeId, section, title, type Catalog } from './SdkCatalog';
import { httpIndex, type Page } from './sdkDirectory';
import { CommandView, Overview, Permissions, ReadExample } from './SdkFlow';
import { ExportView, MethodView, RouteView } from './SdkReference';
import { SessionIndex, SessionView } from './SdkSession';

function renderPage(db: Catalog, body: Page) {
  switch (body.kind) {
    case 'http': return <HttpIndex db={db} />;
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

function HttpIndex({ db }: { db: Catalog }) {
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

export function SdkMap({ db, page }: { db: Catalog; page: { mode: 'Plugin API' | 'HTTP'; entry: { id: string }; body: Page } }) {
  return <>
    <div className="sticky top-0 flex items-center gap-(--layout-lg) border-b border-edge bg-ink py-(--layout-md)">
      <ToggleGroup type="single" variant="segments" aria-label="Reference" value={page.mode}
        onValueChange={value => { if (value) location.hash = value === 'HTTP' ? httpIndex : overview; }}>
        <ToggleGroupItem value="Plugin API">Plugin API</ToggleGroupItem>
        <ToggleGroupItem value="HTTP">HTTP</ToggleGroupItem>
      </ToggleGroup>
    </div>
    <article key={page.entry.id} className="min-w-0 space-y-(--layout-lg) wrap-anywhere py-(--layout-xxl) type-body">
      {renderPage(db, page.body)}
    </article>
  </>;
}
