import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { parseArgs } from 'node:util';
import { opener } from './open.mjs';

const root = resolve(import.meta.dirname, '../..');
const read = path => readFileSync(resolve(root, path), 'utf8');
const json = path => JSON.parse(read(path));
const src = 'apps/vis-companion/src';
const pkg = json('package.json');
const gateway = json('contract/schema/gateway.json');
const sdk = json('contract/schema/sdk.json')['x-vis-sdk'];
const manifest = json('plugins/kanban/plugin.json');
const { runtime } = json('contract/engine/resources/META-INF/vis/distribution.json');

// Keep the list of inputs closed. Do not inspect installed plugins or a running gateway.
const pins = [...read('contract/engine/runtimes.lock')
  .matchAll(/^# interpreter (\S+)\n\S+\/vis-runtime-([^ ]+) ([a-f0-9]+)$/gm)]
  .map(([, alias, name, revision]) => ({ alias, name, revision }));
const wire = read(pkg.exports['./contract']);
const signatures = wire.match(/export interface GatewayJsonRoutes \{([\s\S]*?)\n\}/)[1].trim().split('\n');
const types = new Map(signatures.map(line => {
  const match = line.match(/^\s*'([^']+)': \{ (?:body(\??): ([^;]+); )?response: ([^;]+) \};$/);
  if (!match) throw new Error('Unrecognized GatewayJsonRoutes signature: ' + line);
  const [, id, optional, body, response] = match;
  return [id, { body, optional: Boolean(optional), response }];
}));
const rust = new Map([...read('crates/wire/vis-contract/src/routes_gen.rs')
  .matchAll(/Route \{ method: Method::(\w+), path: "([^"]+)", .*?audience: Audience::Sdk,.*?mutation: (\w+), security: Security::(\w+), protocol_exempt: (\w+)/g)]
  .map(([, method, path, mutation, security, exempt]) =>
    [method.toUpperCase() + ' ' + path, { security, mutation: mutation === 'true', exempt: exempt === 'true' }]));

// Explicit bindings carry the verb and path in their docstrings. Resolve generated
// owner routes in declaration order, then check every name against both SDK stubs.
const backend = `crates/gateway/vis-${runtime}-runtime/sdk/src/blockether/vis/_backend/_route_methods.py`;
const direct = new Map([...read(backend).split('class Routes:')[1].split('class AsyncRoutes:')[0]
  .matchAll(/^    def ([a-z]\w*)\([\s\S]*?"""([A-Z]+ \/v1\/\S+)/gm)]
  .map(([, name, id]) => [id, name]));
const used = new Set(direct.values());
const stubs = read(backend + 'i').split('class Routes:')[1].split('class AsyncRoutes:')
  .map(part => new Set([...part.matchAll(/^    (?:async )?def (\w+)\(/gm)].map(([, name]) => name)));
function clientMethod(id, verb, path, params) {
  let name = direct.get(id);
  if (!name) {
    const words = path.split('/').slice(2).filter(s => !s.startsWith(':') && s !== 'actions');
    name = [verb, ...words].join('_').replaceAll('-', '_');
    if (path.startsWith('/v1/sessions/:sid/')) name = name.replace('_sessions_', '_session_');
    if (params.length > 1 && path.endsWith(':entry-id')) name = name.replace('_entries', '_entry');
    if (used.has(name)) {
      const aliases = { sid: 'session_id', cid: 'client_id' };
      name += '_' + params.map(p => aliases[p.name] ?? p.name.replaceAll('-', '_')).join('_');
    }
    used.add(name);
  }
  if (stubs.length !== 2 || !stubs.every(methods => methods.has(name))) {
    throw new Error('SDK route binding mismatch: ' + id);
  }
  return name;
}

const source = new Map([['gateway.json', gateway]]);
const schemas = Object.create(null);
function schema(id) {
  if (!id || schemas[id]) return;
  const [file, name] = id.includes('#/') ? id.split('#/$defs/') : ['gateway.json', id];
  if (!/^[\w.-]+\.json$/.test(file)) throw new Error('Invalid schema file: ' + file);
  if (!source.has(file)) source.set(file, json('contract/schema/' + file));
  const spec = source.get(file).$defs[name];
  if (!spec) throw new Error('Unknown schema: ' + id);
  const fields = Object.entries(spec.properties ?? {}).map(([name, prop]) => ({
    name, required: spec.required?.includes(name) ?? false, values: prop.enum,
    type: prop.$ref?.split('/').pop() ?? prop.type ?? (prop.enum ? 'enum' : 'JSON'),
    description: prop.description,
  }));
  schemas[id] = { file, name, fields, description: spec.description };
}

const routes = [];
for (const { audience, operations, path, path_parameters } of gateway['x-vis-routes']) {
  if (audience !== 'sdk') continue;
  const params = [...path.matchAll(/:([\w-]+)/g)].map(([, name]) => ({
    name, in: 'path', required: true,
    description: path_parameters?.[name] ?? gateway['x-vis-path-parameters'][name],
  }));
  for (const [verb, op] of Object.entries(operations)) {
    const id = verb.toUpperCase() + ' ' + path;
    const route = rust.get(id);
    if (!route || route.mutation !== (op.tag === 'mutation') || route.exempt !== Boolean(op.protocol_exempt)) {
      throw new Error('Generated Rust route mismatch: ' + id);
    }
    schema(op.request_schema);
    schema(op.response_schema);
    routes.push({
      ...op, id, security: route.security, ts: types.get(id),
      parameters: [...params, ...(op.parameters ?? [])],
      client: op.response === 'websocket' ? undefined : clientMethod(id, verb, path, params),
    });
  }
}
const methods = sdk.operations.map(op => ({
  ...op, routes: [op.route, ...(op.related_routes ?? [])].filter(Boolean),
  denied: sdk.host_denied.includes(op.id),
}));
const ids = new Set(routes.map(route => route.id));
for (const id of [...rust.keys(), ...types.keys(), ...methods.flatMap(m => m.routes)]) {
  if (!ids.has(id)) throw new Error('Missing SDK route: ' + id);
}

const commands = gateway.$defs.plugin_command.properties.operation.enum;
const network = gateway.$defs.plugin_network_rule.properties;
const catalog = {
  protocol: Number(read(src + '/lib/gateway-vocabulary.generated.ts').match(/GATEWAY_PROTOCOL = (\d+)/)[1]),
  runtime, pins, routes, methods, schemas, commands,
  network: { methods: network.method.enum, url: network.url.description, bearer: network.bearer.description },
  tools: manifest.actions.map(action => ({
    ...action, id: manifest.id + '.' + action.kind, tag: action.kind === 'read' ? 'observation' : 'mutation',
    rule: manifest.network?.find(rule => rule.action === action.kind)?.method,
  })),
  exports: Object.entries(pkg.exports).filter(([, path]) => path)
    .map(([name, path]) => ({ id: pkg.name + name.slice(1), name, path })),
};

function styles() {
  const tokens = read(src + '/tokens.css').replaceAll(/--spacing\(([\d.]+)\)/g, (_, n) => n / 4 + 'rem')
    .replace('@variant mouse', '@media (width >= 40rem) and (pointer: fine)')
    .replace('@variant pointer-fine', '@media (pointer: fine)');
  const palettes = read(src + '/lib/themes.generated.css').match(/^[\s\S]*?\[data-theme='blockether-dark'\][\s\S]*?\n\}/)[0];
  const dir = resolve(root, 'apps/vis-companion/node_modules/@fontsource-variable/jetbrains-mono');
  const font = resolve(dir, 'files/jetbrains-mono-latin-wght-normal.woff2');
  const face = existsSync(font) ? `/* ${read(dir + '/LICENSE')} */
@font-face { font-family: 'JetBrains Mono Variable'; font-weight: 100 800;
src: url(data:font/woff2;base64,${readFileSync(font).toString('base64')}) format('woff2'); }` : '';
  return [face, tokens, palettes, read('plugins/map/map.css')].join('\n');
}

const { values } = parseArgs({ options: {
  out: { type: 'string' }, open: { type: 'boolean' }, stdout: { type: 'boolean' },
} });
if (values.stdout && (values.open || values.out !== undefined)) {
  throw new Error('Use --stdout without --open and --out.');
}
const page = read('plugins/map/index.html')
  .replace('/* styles */', styles)
  .replace('/* catalog */', () => JSON.stringify(catalog).replaceAll('<', '\\u003c'))
  .replace('/* explorer */', () => read('plugins/map/explorer.js'));
if (values.stdout) {
  process.stdout.write(page);
} else {
  const target = resolve(values.out ?? resolve(root, 'plugins/node_modules/.cache/vis-sdk-map.html'));
  if (!/\.html?$/i.test(target)) throw new Error('Choose an .html file for --out.');
  mkdirSync(dirname(target), { recursive: true });
  writeFileSync(target, page);
  console.log(`SDK map · ${routes.length} routes · ${types.size} typed JSON calls · ${methods.length} methods\n${target}`);
  if (values.open) {
    const [command, ...args] = opener(target);
    execFileSync(command, args, { stdio: 'inherit', shell: false });
  }
}
