const byId = id => document.getElementById(id);
const db = JSON.parse(byId('catalog').textContent);
const capitalize = text => text[0].toUpperCase() + text.slice(1);
const runtime = capitalize(db.runtime);
const typed = db.routes.filter(route => route.ts).length;
const commandRoute = db.routes.find(route => route.request_schema === 'plugin_command').id;
const firstWrite = db.tools.find(tool => tool.tag === 'mutation');
const firstRead = db.tools.find(tool => tool.tag === 'observation');
const safe = value => String(value).replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;').replaceAll('"', '&quot;');
const href = (mode, id) => '#' + mode + '/' + encodeURIComponent(id);
const link = (mode, id, label = id) => `<a class="jump" href="${href(mode, id)}">${safe(label)} ↗</a>`;
const lines = values => values.filter(Boolean).join('');
const group = (title, body) => `<section><h2>${safe(title)}</h2>${body}</section>`;
const rows = values => '<dl>' + lines(values.map(([key, value]) => value && `<dt>${safe(key)}</dt><dd>${safe(value)}</dd>`)) + '</dl>';
const label = (tag, title, caption) => `<div class="overline">${safe(tag)}</div><h1>${safe(title)}</h1>${caption ? `<p>${safe(caption)}</p>` : ''}`;
const chip = text => `<code>${safe(text)}</code>`;
const flowLink = id => link('flows', id);
const routeLink = id => link('routes', id);
const exportsLink = name => link('exports', db.exports.find(item => item.name === name).id);
const security = {
  Gateway: 'Gateway authentication', Public: 'Public', ContentTicket: 'Content ticket',
  GatewayOrContentTicket: 'Gateway or content ticket',
};

const commands = {
  install: ['Install a package', 'Package + id', 'Supply the current digest when replacing a package. An update preserves the disabled flag.', 'An enabled package must open existing data unchanged. A new state starts at revision 0.'],
  read: ['Read saved state', 'Plugin id', 'A supplied digest must match. A missing installation returns installed=false.', 'Read the active snapshot without invoking the worker or server.'],
  dispatch: ['Submit a panel action', 'Digest + action', 'The package must be enabled. Check the declared action and the current revision for each write.', 'A read returns the current state. Writes call the server directly and must advance the revision by one.'],
  worker: ['Run a session tool', 'Digest + sid + action', 'Verify the live session and enabled package. Check the declared action and its arguments.', 'The optional worker can reply without writing. Only a mutation can dispatch the same action kind to the server.'],
  enable: ['Enable a package', 'Current digest', 'Rotate the package digest and stop any previous runtime.', 'Open the stored state and publish the enabled package only on success.'],
  disable: ['Disable a package', 'Current digest', 'Rotate the package digest and stop the runtime.', 'Keep the package and its data. Reject new actions until enabled.'],
  uninstall: ['Remove a package', 'Current digest', 'Remove the package and stop the runtime.', 'Retain the stored state. A future package with this id can read it.'],
  permissions: ['Set network permissions', 'Digest + grants', 'The gateway owner selects declared action names. Submit the full replacement list.', 'Changing grants rotates the digest. An empty list revokes all network grants. Installing an update clears previous approvals.'],
};
const flows = [
  { id: 'overview', name: 'Contract & clients', section: 'Architecture', search: ['Rust', 'TypeScript', runtime, ...db.pins.flatMap(p => [p.alias, p.name])] },
  { id: 'network', name: 'Network permissions', section: 'Architecture', search: ['network', 'grant', 'bearer', 'endpoint'] },
  ...db.tools.map(tool => ({ ...tool, section: 'Session tools', search: [tool.description, tool.tag] })),
  ...db.commands.map(id => ({ id, section: 'Plugin commands', search: commands[id] })),
];
const modes = {
  flows: { title: 'Flows', items: flows },
  routes: { title: 'Routes', items: db.routes, filter: 'section' },
  methods: { title: 'Methods', items: db.methods, filter: 'scope' },
  exports: { title: 'Exports', items: db.exports },
};

function diagram(nodes, tree = false) {
  function box([kind, title], index) {
    return `<button type="button" class="node" data-index="${index}" aria-pressed="${index === 0}">
      <span>${safe(kind)}</span><strong>${safe(title)}</strong></button>`;
  }
  const graph = nodes.map(box).join('');
  return `<div class="canvas"><div class="${tree ? 'tree' : 'path'}" style="--count:${nodes.length - (tree ? 1 : 0)}">${graph}</div></div>
    <div class="inspect" aria-live="polite">${nodes.map(([kind, title, description, source, links], index) =>
      `<article ${index ? 'hidden' : ''}><h2>${safe(kind)} / ${safe(title)}</h2><p>${safe(description)}</p>
      <div class="source">${safe(source)}</div>${links || ''}</article>`).join('')}</div>`;
}

function overview() {
  const operation = db.methods.find(method => method.routes.length > 1);
  const nodes = [
    ['Source', 'contract/schema', 'Gateway routes and wire objects live in gateway.json. The SDK operation table lives in sdk.json. Select a branch to inspect its role.', 'contract/schema/{gateway,sdk}.json', routeLink(commandRoute)],
    ['Rust', 'vis-contract', 'Generated route definitions carry the request and response formats, mutation flag, security mode and protocol exemption. The gateway applies the access checks.', 'crates/wire/vis-contract/src/routes_gen.rs', routeLink(commandRoute)],
    ['TypeScript', 'vis-sdk-ts', `Trusted applications use ${typed} typed JSON calls. Plugin panels use the frame bridge. Server and worker modules run on the gateway.`, 'plugins/sdk/index.ts', exportsLink('.') + exportsLink('./plugin') + exportsLink('./frame')],
    [runtime, 'SDK methods', 'High-level operations can combine several routes or run locally. Low-level route clients expose sync and async calls. A session tool runs through the active client extension.', 'contract/schema/sdk.json · x-vis-sdk', link('methods', operation.id) + flowLink(firstRead.id)],
    ...db.pins.map(pin => [capitalize(pin.name) + (pin.alias === '-' ? '' : ' · ' + pin.alias), 'Session tools', 'An external interpreter uses its own bindings to invoke the same declared session tools. Its pin identifies a runtime build, not a generated HTTP client.', 'contract/engine/runtimes.lock · ' + pin.revision.slice(0, 12), flowLink(firstWrite.id)]),
  ];
  return label('Architecture', 'Contract & clients', 'Follow the shared definitions into each SDK or runtime. Select a node to inspect it.')
    + diagram(nodes, true)
    + group('Follow a call', `<div class="examples">${[
      ['Agent reads a board', flowLink(firstRead.id)],
      ['Worker forwards a write', flowLink(firstWrite.id)],
      ['Owner grants network access', link('flows', 'network', 'Review permissions')],
    ].map(([title, target]) => `<div>${title}<br>${target}</div>`).join('')}</div>`);
}

function network() {
  const rule = db.network;
  return label('Architecture / Server', 'Network permissions', 'A network grant belongs to one declared write action. Agent access and network approval are separate decisions.')
    + diagram([
      ['Manifest', 'Declare', 'Choose one non-read action, one HTTP method and one fixed public HTTPS endpoint. Duplicate rules for the same action are invalid.', 'plugins/sdk/network.ts', exportsLink('./plugin')],
      ['Owner', 'Approve', 'Open Settings → Plugins → Permissions. Send the full set of approved action names with the package digest. An omitted action loses permission.', 'plugin_command.grants', flowLink('permissions')],
      ['Gateway', 'Match action', 'A declared action without approval returns HTTP 403. A read or a direct worker reply cannot issue this server request.', 'plugin_manifest.network · plugin_manifest.grants', flowLink('worker')],
      ['Server', 'Call once', 'The server handler receives network(body?). It cannot choose a different endpoint. The gateway supplies any authorized credential.', 'plugins/sdk/plugin.ts · PluginNetwork', flowLink('dispatch')],
    ]) + group('Request boundary', rows([
      ['Methods', rule.methods.join(' / ')], ['Endpoint', rule.url], ['Bearer', rule.bearer],
      ['Example', db.tools.some(tool => tool.rule) ? 'Inspect each tool for its declared method.' : 'The public Kanban example declares no network rules.'],
    ]));
}

function tool(item) {
  const read = item.tag === 'observation';
  const [namespace, kind] = item.id.split('.');
  const args = item.params.map(name => `${name}="<${name}>"`).join(', ');
  const positional = item.params.map(name => ` "<${name}>"`).join('');
  return label('Session tool / ' + item.tag, item.id + '(' + item.params.join(', ') + ')', item.description)
    + diagram([
      ['Companion', 'Agent grant', 'The owner opens the enabled panel in an active idle session and turns on Agent. Keep the session visible. Browser control shares this extension slot.', 'apps/vis-companion/src/plugins/client.ts', flowLink('enable')],
      ['Gateway', 'Validate', 'Check the current digest, session id, declared action and required string arguments. The Companion sends the worker command on the owner’s behalf.', 'PluginCommand · worker', routeLink(commandRoute)],
      ['Worker', read ? 'Reply' : 'Dispatch', read ? 'The example returns the current board. A read can never dispatch a mutation.' : 'This worker forwards the same action kind. A worker can also reply with JSON without changing state.', 'plugins/kanban/worker.ts', flowLink('worker')],
      read ? ['Result', 'No write', 'Return the result to the calling agent without invoking the server. Without a worker a read returns the saved state.', 'PluginSnapshot · result']
        : ['Server', 'Commit', 'Check the new state and require revision + 1. Recheck the active package before saving the state.', 'plugins/kanban/server.ts', exportsLink('./plugin')],
    ]) + group('Session bindings', rows([
      [runtime, `await ${item.id}(${args})`],
      ...db.pins.map(pin => [capitalize(pin.name), `@(${namespace}/${kind}${positional})`]),
      ['Arguments', item.params.length ? 'Required strings, including ids.' : 'None'],
      ['Network', item.rule ? item.rule + ' · owner approval required' : 'No declared endpoint'],
    ])) + link('flows', 'network', 'Network permissions');
}

function command(item) {
  const [title, fields, check, result] = commands[item.id];
  return label('Plugin command / ' + item.id, title, check)
    + diagram([
      ['Caller', 'Owner', 'Only the gateway owner can use this plugin route. A panel asks the Companion host to perform the call. The frame receives no gateway token.', 'plugin_command · ' + item.id, routeLink(commandRoute)],
      ['Input', fields, check, 'contract/schema/gateway.json · plugin_command', exportsLink('./contract')],
      ['Outcome', 'PluginSnapshot', result, 'crates/gateway/vis-gateway-server/src/turns/plugins.rs', routeLink(commandRoute)],
    ]) + group('Effect', `<p>${safe(result)}</p>`)
    + (item.id === 'permissions' ? link('flows', 'network', 'Network permissions') : '')
    + (item.id === 'worker' ? db.tools.map(t => flowLink(t.id)).join('') : '');
}

function flow(item) {
  if (item.id === 'overview') return overview();
  if (item.id === 'network') return network();
  return item.kind ? tool(item) : command(item);
}

function schema(title, id) {
  if (!id) return '';
  const shape = db.schemas[id];
  return `<details><summary>${safe(title)} · ${safe(shape.name)} (${shape.fields.length} fields)</summary>
    <div class="source">contract/schema/${safe(shape.file)}<wbr>#/$defs/${safe(shape.name)}</div>
    ${shape.description ? `<p>${safe(shape.description)}</p>` : ''}
    ${rows(shape.fields.map(field => [field.name + (field.required ? '' : '?'),
      [field.values?.join(' | ') ?? field.type, field.description].filter(Boolean).join(' · ')]))}</details>`;
}

function route(item) {
  const methods = db.methods.filter(method => method.routes.includes(item.id));
  const signature = item.ts;
  const gate = security[item.security] ?? item.security;
  return label(item.section + ' / ' + item.tag, item.id, item.summary)
    + `<div class="chain">${[gate, item.request, item.response].map(chip).join(' → ')}</div>`
    + `<p>${safe(item.description)}</p>`
    + group('Access', rows([
      ['Rust security', 'Security::' + item.security],
      ['Protocol', item.protocol_exempt ? 'Exempt' : 'Gateway · ' + db.protocol],
      ['SDK owner flag', item.sdk_owner ? 'sdk_owner = true' : null],
      ['Extension', item.extension], ['401', item.statuses?.['401']?.description], ['403', item.statuses?.['403']?.description],
    ]))
    + group('Bindings', rows([
      ['TypeScript', signature ? (signature.body ? signature.body + (signature.optional ? '?' : '') : 'No body') + ' → Promise<' + signature.response + '>' : 'Outside GatewayJsonRoutes'],
      [runtime, item.client ? 'client.routes.' + item.client + ' · sync / async' : 'Unsupported transport'],
    ]) + methods.map(method => link('methods', method.id)).join('') + (signature ? exportsLink('.') : ''))
    + (item.id === commandRoute ? group('Plugin commands', db.commands.map(flowLink).join('')) : '')
    + (item.parameters.length ? group('Parameters', rows(item.parameters.map(param => [param.name, [param.in, param.required && 'required', param.description].filter(Boolean).join(' · ')]))) : '')
    + schema('Request', item.request_schema) + schema('Response', item.response_schema)
    + `<details><summary>HTTP responses</summary>${rows(Object.entries(item.statuses ?? {}).map(([status, value]) => [status, value.description]))}</details>`;
}

function method(item) {
  const routes = item.routes.map(id => db.routes.find(route => route.id === id));
  const mapped = ['path', 'query', 'body', 'body_value', 'derived', 'defaults', 'rename', 'expand', 'keep_null']
    .filter(key => item[key] && Object.keys(item[key]).length);
  return label(runtime + ' / ' + item.scope + ' / ' + item.kind, item.id, item.params.length ? 'Parameters in declaration order' : 'No declared parameters')
    + item.params.map(chip).join(' ')
    + group('Access', rows([
      ['Host extension', item.denied ? 'Denied by host_denied' : item.host_mode ?? 'No host mode declared'],
      ['Streaming', item.stream ? 'Yes' : 'No'],
    ]))
    + group('Gateway routes', routes.length ? routes.map(route => `<div>${route.id === item.route ? 'Direct' : 'Related'} ${routeLink(route.id)}</div>
      <p>${safe([route.tag, security[route.security], route.statuses?.['403']?.description].filter(Boolean).join(' · '))}</p>`).join('') : '<p>No gateway route is declared for this operation.</p>')
    + (mapped.length ? group('Argument mapping', rows(mapped.map(key => [key, JSON.stringify(item[key])]))) : '')
    + '<div class="source">contract/schema/sdk.json · x-vis-sdk.operations</div>';
}

const descriptions = {
  '.': 'Use createVisClient with a gateway URL or gatewayRoutes with a trusted host transport. Keep gateway credentials out of panels and distributable packages.',
  './contract': 'Use generated wire types and GatewayJsonRoutes in a trusted typed client.',
  './plugin': 'Validate requests and state with defineServer. Optionally add defineWorker for session tools.',
  './frame': 'Mount a sandboxed panel and send actions through the host bridge.',
  './theme': 'Read theme definitions for the Companion panel.',
  './tsconfig.json': 'Extend the shared compiler settings in a plugin project.',
  './components/*': 'Import a Companion component by name, for example Button.',
  './hooks/*': 'Reuse Companion hooks in the interactive panel.',
  './lib/*': 'Import shared helpers. The package excludes internal test and fixture paths.',
  './styles.css': 'Import the shared Companion styles from the view entry point.',
};
function entry(item) {
  return label('Package export', item.id, descriptions[item.name])
    + group('Resolves to', chip(item.path))
    + group('Related calls', item.name === '.' || item.name === './contract'
      ? db.routes.filter(route => route.id.includes('/v1/plugins')).map(route => routeLink(route.id)).join('')
      : [flowLink('dispatch'), flowLink('worker'), flowLink(firstWrite.id)].join(''));
}

let mode;
let selected;
const filter = byId('filter');
const list = byId('list');
const detail = byId('detail');
const browse = byId('browse');
const phone = matchMedia('(max-width: 46rem)');
const render = { flows: flow, routes: route, methods: method, exports: entry };
const select = byId('scope');
const active = yes => yes ? ' aria-current="page"' : '';
const searchText = item => [
  item.id, item.name, item.section, item.scope, item.summary, item.response, item.tag,
  item.security, item.client, item.request_schema, item.response_schema, item.ts?.body, item.ts?.response,
  ...(item.search ?? []), ...(item.routes ?? []), ...(item.params ?? []),
].join(' ').toLowerCase();

function results() {
  const view = modes[mode];
  const scope = select.querySelector('select')?.value;
  const terms = filter.value.toLowerCase().trim().split(/\s+/);
  const items = view.items.filter(item => (!scope || item[view.filter] === scope)
    && terms.every(term => searchText(item).includes(term)));
  byId('matches').textContent = `${items.length} / ${view.items.length} ${view.title.toLowerCase()}`;
  let previous;
  list.innerHTML = items.map(item => {
    const group = item.section ?? item.scope;
    const heading = previous !== group ? `<h2>${safe(group)}</h2>` : '';
    previous = group;
    const label = mode === 'routes' ? `<b>${safe(item.id.split(' ')[0])}</b> ${safe(item.id.split(' ')[1])}`
      : safe(item.name && mode === 'flows' ? item.name : item.id);
    return `${heading}<a href="${href(mode, item.id)}"${active(item === selected)}>${label}</a>`;
  }).join('') || '<p>No matches. Change the filter or try another tab.</p>';
}

function picker(open) {
  browse.setAttribute('aria-expanded', String(open));
  byId('layout').classList.toggle('choosing', open);
  if (open) filter.focus();
}

function show() {
  const [key, id] = location.hash.slice(1).split('/');
  const next = Object.hasOwn(modes, key) ? key : 'flows';
  const view = modes[next];
  selected = view.items.find(item => encodeURIComponent(item.id) === id) ?? view.items[0];
  const nextHash = href(next, selected.id);
  if (mode !== next) {
    mode = next;
    filter.value = '';
    filter.placeholder = 'Filter ' + view.title.toLowerCase();
    filter.setAttribute('aria-label', filter.placeholder);
    select.innerHTML = view.filter ? `<select aria-label="Filter by ${view.filter}"><option value="">All ${view.filter}s</option>
      ${[...new Set(view.items.map(item => item[view.filter]))].sort().map(value => `<option>${safe(value)}</option>`).join('')}</select>` : '';
    byId('modes').innerHTML = Object.entries(modes).map(([name, item]) =>
      `<a href="${href(name, item.items[0].id)}"${active(mode === name)}>${item.title}<small>${item.items.length}</small></a>`).join('');
  }
  picker(false);
  browse.textContent = 'Browse ' + view.title.toLowerCase() + ' (' + view.items.length + ')';
  results();
  if (!list.querySelector('[aria-current]')) {
    filter.value = '';
    if (select.firstChild) select.firstChild.value = '';
    results();
  }
  const current = list.querySelector('[aria-current]');
  if (!phone.matches && current?.hash === nextHash) current.scrollIntoView({ block: 'nearest' });
  detail.innerHTML = `<div class="page">${render[mode](selected)}</div>`;
  detail.scrollTop = 0;
  document.title = (selected.name && mode === 'flows' ? selected.name : selected.id) + ' · Vis SDK map';
}

function theme(dark) {
  document.documentElement.dataset.theme = dark ? 'blockether-dark' : 'blockether-light';
  byId('theme').textContent = dark ? '☼ Light' : '◐ Dark';
}
byId('protocol').textContent = 'Protocol ' + db.protocol;
byId('theme').onclick = () => theme(document.documentElement.dataset.theme === 'blockether-light');
theme(matchMedia('(prefers-color-scheme: dark)').matches);
filter.oninput = results;
select.onchange = results;
browse.onclick = () => picker(browse.getAttribute('aria-expanded') === 'false');
phone.onchange = () => picker(false);
detail.onclick = event => {
  const node = event.target.closest('.node');
  if (!node) return;
  for (const button of detail.querySelectorAll('.node')) button.setAttribute('aria-pressed', String(button === node));
  detail.querySelectorAll('article').forEach((article, index) => { article.hidden = index !== Number(node.dataset.index); });
};
document.addEventListener('keydown', event => {
  if (event.key === '/' && event.target !== filter && !event.metaKey && !event.ctrlKey) {
    event.preventDefault();
    if (phone.matches) picker(true);
    filter.focus();
    filter.select();
  } else if (event.key === 'Enter' && event.target === filter) {
    list.querySelector('a')?.click();
  } else if (event.key === 'Escape') {
    if (filter.value) { filter.value = ''; results(); }
    else { picker(false); detail.focus(); }
  }
});
document.addEventListener('click', event => {
  const anchor = event.target.closest('a');
  if (anchor && anchor.hash === location.hash) show();
});
window.addEventListener('hashchange', show);
show();
