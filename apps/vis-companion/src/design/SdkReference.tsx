import type { ReactNode } from 'react';
import { commandId, exportId, heading, jump, methodId, overview, routeId, scopeLabel, section, title, writeLabel } from './SdkCatalog';
import type { Catalog, Method, PackageExport, Route } from './SdkCatalog';

function Rows({ items }: { items: [string, ReactNode][] }) {
  return <dl className="divide-y divide-edge border-y border-edge">
    {items.map(([name, value]) => value && <div key={name}
      className="grid gap-(--layout-xs) py-(--layout-sm) sm:grid-cols-[1fr_3fr] sm:gap-(--layout-lg)">
      <dt className="text-dialog-hint">{name}</dt><dd>{value}</dd>
    </div>)}
  </dl>;
}

const access = new Map([
  ['Gateway', 'Gateway authentication'], ['Public', 'Public'], ['ContentTicket', 'Content ticket'],
  ['GatewayOrContentTicket', 'Gateway or content ticket'],
]);

export function Fields({ db, label, id }: { db: Catalog; label: string; id?: string }) {
  if (!id) return null;
  const shape = db.schemas[id];
  return <details className={section}>
    <summary className="cursor-pointer emphasis-strong">{label} · {shape.name}</summary>
    <p className="text-dialog-hint">contract/schema/{shape.file}<wbr />#/$defs/{shape.name}</p>
    {shape.description && <p>{shape.description}</p>}
    {shape.fields.length > 0 && <Rows items={shape.fields.map(field => [
      field.name + (field.required ? '' : '?'),
      <><code>{field.values?.join(' | ') ?? field.type}</code>{field.description && <p>{field.description}</p>}</>,
    ])} />}
  </details>;
}

export function RouteView({ db, item }: { db: Catalog; item: Route }) {
  const methods = db.methods.filter(method => method.routes.includes(item.id));
  const signature = item.ts;
  return <>
    <p className="text-dialog-hint">{item.section} / {item.tag}</p>
    <h2 className={heading}>{item.id}</h2>
    <p className="emphasis-label">{item.summary}</p>
    <p>{item.description}</p>
    <Rows items={[
      ['Access', access.get(item.security) ?? item.security],
      ['Protocol', item.protocol_exempt ? 'Exempt' : 'Gateway · ' + db.protocol],
      ['SDK owner flag', item.sdk_owner && 'sdk_owner = true'],
      ['Plugin access', item.extension],
      ['Body → response', item.request + ' → ' + item.response],
      ['TypeScript', signature ? (signature.body ? signature.body + (signature.optional ? '?' : '') : 'No body')
        + ' → Promise<' + signature.response + '>' : 'Outside GatewayJsonRoutes'],
      [title(db.runtime), item.client ? 'client.routes.' + item.client + ' · sync / async' : 'Unsupported transport'],
      ['Rust', 'vis_contract · Security::' + item.security],
    ]} />
    {item.request_schema === 'plugin_command' && <section>
      <h3 className={heading}>Plugin commands</h3>
      <div className="flex flex-wrap gap-x-(--layout-lg)">
        {db.commands.map(op => <a key={op} className={jump} href={'#' + commandId(op)}>{op}</a>)}
      </div>
    </section>}
    {!!methods.length && <section>
      <h3 className={heading}>Plugin API</h3>
      {methods.map(method => <div key={method.id}>
        <a className={jump} href={'#' + methodId(method.id)}>{method.id}</a>
        {method.route === item.id && !!method.mapping.length &&
          <Rows items={method.mapping.map(([key, value]) => [key, <code key={key}>{JSON.stringify(value)}</code>])} />}
      </div>)}
    </section>}
    {!!item.parameters.length && <section><h3 className={heading}>Parameters</h3>
      <Rows items={item.parameters.map(param => [
        param.name, [param.in, param.required && 'required', param.description].filter(Boolean).join(' · '),
      ])} />
    </section>}
    <Fields db={db} id={item.request_schema} label="Request" />
    <Fields db={db} id={item.response_schema} label="Response" />
    <h3 className={heading}>HTTP responses</h3>
    <Rows items={Object.entries(item.statuses ?? {}).map(([status, value]) => [status, value.description])} />
  </>;
}

export function MethodView({ db, item }: { db: Catalog; item: Method }) {
  return <>
    <h2 className={heading}>{item.id}</h2>
    <p>The {title(db.runtime)} binding exposes this {item.kind} in the <code>{scopeLabel(item)}</code> context.</p>
    <Rows items={[
      ['Parameters', item.params.join(', ') || 'None'],
      ['Plugin access', item.denied ? 'Denied by host_denied' : item.host_mode ?? 'No host mode declared'],
      ['Streaming', item.stream ? 'Yes' : 'No'],
    ]} />
    {!!item.routes.length && <div className="flex flex-wrap gap-x-(--layout-lg)">
      {item.routes.map((id, index) => <a key={id} className={jump} href={'#' + routeId(id)}>
        {id === item.route ? 'View HTTP contract' : 'Related HTTP contract ' + (index + 1)}
      </a>)}
    </div>}
    <p className="text-dialog-hint">contract/schema/sdk.json · x-vis-sdk.operations</p>
  </>;
}

const roles = new Map([
  ['.', 'Use createVisClient with a gateway URL or gatewayRoutes with a trusted host transport. Keep credentials on the host.'],
  ['./contract', 'Generated wire types and GatewayJsonRoutes describe the data exchanged with the gateway.'],
  ['./plugin', 'Validate requests and state with defineServer. Optionally add defineWorker for session tools.'],
  ['./frame', 'Mount a sandboxed panel and send actions through the host bridge.'],
  ['./theme', 'Read Companion theme bindings for the panel.'],
  ['./tsconfig.json', 'Extend the shared compiler settings in a plugin project.'],
  ['./components/*', 'Import a Companion component by name, such as Button.'],
  ['./hooks/*', 'Reuse Companion hooks in the interactive panel.'],
  ['./lib/*', 'Import shared helpers. The package excludes internal test and fixture paths.'],
  ['./styles.css', 'Import Companion styles directly from the view entry point.'],
]);

export function ExportView({ db, item }: { db: Catalog; item: PackageExport }) {
  return <>
    <p className="text-dialog-hint">TypeScript / package export</p>
    <h2 className={heading}>{item.id}</h2>
    <p>{roles.get(item.name)}</p>
    <Rows items={[[item.id, item.path]]} />
    <h3 className={heading}>Related calls</h3>
    <div className="flex flex-wrap gap-x-(--layout-lg)">
      <a className={jump} href={'#' + overview}>{writeLabel(db)}</a>
      {item.name !== '.' && <a className={jump} href={'#' + exportId(db.exports[0].id)}>Host client</a>}
    </div>
  </>;
}
