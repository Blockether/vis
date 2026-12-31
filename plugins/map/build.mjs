import { execFileSync } from 'node:child_process';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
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
const panel = JSON.parse(read('plugins/PANEL.md').split('### contract.json')[1].split('```json')[1].split('```')[0]);
const action = panel.$defs.action.oneOf[0];
const param = action.required.find(name => name !== 'kind');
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

// Hand-written methods carry the verb and path in their docstrings, and the table _NAMES
// has the other names that do not follow from the route. Resolve the rest in declaration
// order, then check every name against both SDK stubs.
const backend = `crates/gateway/vis-${runtime}-runtime/sdk/src/blockether/vis/_backend/_route_methods.py`;
const [written, maker] = read(backend).split('class Routes:')[1].split('class AsyncRoutes:');
const direct = new Map([
  ...[...written.matchAll(/^    def ([a-z]\w*)\([\s\S]*?"""([A-Z]+ \/v1\/\S+)/gm)].map(([, name, id]) => [id, name]),
  ...[...maker.matchAll(/^    "([A-Z]+ \/v1\/\S+)": "(\w+)",$/gm)].map(([, id, name]) => [id, name]),
]);
const aliases = Object.fromEntries([...maker.matchAll(/^    "(\w+)": "(\w+)",$/gm)].map(([, short, name]) => [short, name]));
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
    type: prop.$ref?.split('/').pop() ?? (Array.isArray(prop.type) ? prop.type.join(' | ') : prop.type)
      ?? (prop.enum ? 'enum' : 'JSON'),
    description: prop.description,
  }));
  schemas[id] = { file, name, fields, description: spec.description };
}

// CALLS defines the shared argument order. The project declaration supplies
// actual names, parameter docs and result shapes for the TypeScript example.
const guide = read('crates/sdk/vis-lang/src/lib.rs');
const [, count, table] = guide.match(/pub const CALLS: .*?; (\d+)\] = \[([\s\S]*?)\n\];/);
const project = json('crates/lang/vis-lang-javascript/declaration.json');
const calls = [...table.matchAll(/\("(\w+)", &(\[[^\]]*\])\)/g)].map(([, name, args]) => {
  const tool = project.groups[0].methods.find(method => method.id === name);
  if (!tool) throw new Error('Missing project tool: ' + name);
  const params = [...JSON.parse(args), 'cwd'].map(arg => {
    const param = tool.parameters.find(item => item.name === arg);
    if (!param) throw new Error(`Missing ${name} parameter: ${arg}`);
    return { name: arg, doc: param.doc, required: param.required,
      type: Array.isArray(param.type) ? param.type.join(' | ') : param.type };
  });
  const result = tool.result.$ref.split('/schema/')[1];
  schema(result);
  return { name, params, result, summary: tool.doc.split('\n')[0], tag: tool.tag };
});
if (calls.length !== Number(count)) throw new Error('Unrecognized vis_lang::CALLS entry.');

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
  id: op.id, scope: op.scope, kind: op.kind, params: op.params, stream: op.stream, host_mode: op.host_mode,
  route: op.route, routes: [op.route, ...(op.related_routes ?? [])].filter(Boolean),
  mapping: ['path', 'query', 'body', 'body_value', 'derived', 'defaults', 'rename', 'expand', 'keep_null']
    .filter(key => op[key] && Object.keys(op[key]).length).map(key => [key, op[key]]),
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
  session: { alias: project.alias, calls },
  network: { methods: network.method.enum, url: network.url.description, bearer: network.bearer.description },
  logo: 'data:image/png;base64,' + readFileSync(resolve(root, 'apps/vis-companion/public/vis-logo.png')).toString('base64'),
  example: { id: panel['x-plugin'].id, kind: action.properties.kind.const, param, maxLength: action.properties[param].maxLength },
  exports: Object.entries(pkg.exports).filter(([, path]) => path)
    .map(([name, path]) => ({ id: pkg.name + name.slice(1), name, path })),
};

const { values } = parseArgs({ options: {
  catalog: { type: 'boolean' }, out: { type: 'string' }, open: { type: 'boolean' }, stdout: { type: 'boolean' },
} });
if (values.stdout && (values.open || values.out !== undefined)) {
  throw new Error('Use --stdout without --open and --out.');
}
// Update the public terminology only in prose. Keep paths, field names, enums
// and inline protocol examples exactly as declared.
function display(key, value) {
  if (!['description', 'summary'].includes(key) || typeof value !== 'string') return value;
  return value.replace(/`[^`]*`|\b(?:[Aa]n )?[Ee]xtensions?\b/g, word => word.startsWith('`') ? word
    : word.replace(/([Aa])n /, '$1 ').replace('Extension', 'Plugin').replace('extension', 'plugin'));
}
const catalogJson = JSON.stringify(catalog, display).replaceAll('<', '\\u003c');
if (values.catalog) {
  process.stdout.write(catalogJson);
} else {
  // The design server runs in development. Its child must bundle React's production JSX runtime.
  process.env.NODE_ENV = 'production';
  const { pluginView } = await import('../../apps/vis-companion/scripts/plugin-view.mjs');
  const bundle = await pluginView(resolve(root, src, 'design'), "import '@/index.css'; import '@/design/SdkMap';");
  const licenses = ['hanken-grotesk', 'jetbrains-mono'].map(name =>
    read('resources/vis-docs/assets/fonts/LICENSE-' + name + '.txt')).join('\n');
  const page = read('plugins/map/index.html')
    .replace('</head>', () => '<!--\n' + licenses + '\n-->\n</head>')
    .replace('/* catalog */', () => catalogJson)
    .replace('/* explorer */', () => bundle.replaceAll(/<\/script/gi, '<\\/script'));
  if (values.stdout) {
    process.stdout.write(page);
  } else {
    const target = resolve(values.out ?? resolve(root, 'plugins/node_modules/.cache/vis-sdk-map.html'));
    if (!/\.html?$/i.test(target)) throw new Error('Choose an .html file for --out.');
    mkdirSync(dirname(target), { recursive: true });
    writeFileSync(target, page);
    console.log(`Vis Plugin SDK · ${routes.length} routes · ${types.size} typed JSON calls · ${methods.length} methods\n${target}`);
    if (values.open) {
      const [command, ...args] = opener(target);
      execFileSync(command, args, { stdio: 'inherit', shell: false });
    }
  }
}
