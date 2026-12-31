#!/usr/bin/env node
import { existsSync, readFileSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import gateway from '../../contract/schema/gateway.json' with { type: 'json' };
import { rolldown } from 'rolldown';
import { validNetwork } from './network.ts';

if (!process.argv[2]) throw Error('Usage: vis-sdk-ts-build <app-directory>');
const directory = resolve(process.argv[2]);
const invocation = gateway.$defs.plugin_invocation;
const packageFields = gateway.$defs.plugin_package.properties;
const manifestFields = gateway.$defs.plugin_manifest.properties;
const actionFields = gateway.$defs.plugin_action_spec.properties;
const quote = JSON.stringify;
const title = name => name[0].toUpperCase() + name.slice(1);
const write = (file, source) => {
  const header = file.endsWith('.ts') ? '// Generated from contract.json by sdk/build.mjs. Do not edit.\n' : '';
  writeFileSync(join(directory, file), header + source.trim() + '\n');
};

function typeFor(field, prefix) {
  if (field.$ref) return prefix + title(field.$ref.split('/').pop());
  if ('const' in field) return quote(field.const);
  if (field.enum) return field.enum.map(value => quote(value)).join(' | ');
  if (field.anyOf || field.oneOf) return (field.anyOf ?? field.oneOf).map(item => typeFor(item, prefix)).join(' | ');
  if (field.type === 'array') return 'Array<' + typeFor(field.items, prefix) + '>';
  if (field.type === 'object') return '{ ' + Object.entries(field.properties)
    .map(([key, inner]) => key + (field.required.includes(key) ? ': ' : '?: ') + typeFor(inner, prefix) + ';').join(' ') + ' }';
  return field.type === 'integer' ? 'number' : field.type;
}

// Fail closed on new schema features instead of generating a weaker validator.
function guard(schema, value, defs) {
  function allow(...keys) {
    for (const key of Object.keys(schema)) {
      if (!['description', ...keys].includes(key)) throw Error('Unsupported plugin constraint: ' + key);
    }
  }
  if (schema.$ref) {
    allow('$ref');
    const [, root, key, ...path] = schema.$ref.split('/');
    if (root !== '$defs' || !Object.hasOwn(defs, key)) throw Error('Expected local definition.');
    return path.length ? guard(path.reduce((node, id) => node[id], defs[key]), value, defs)
      : `is${title(key)}(${value})`;
  }
  if ('const' in schema) {
    allow('const');
    return `${value} === ${quote(schema.const)}`;
  }
  if (schema.enum) {
    allow('enum');
    return `(${schema.enum.map(item => `${value} === ${quote(item)}`).join(' || ')})`;
  }
  if (schema.oneOf || schema.anyOf) {
    allow(schema.oneOf ? 'oneOf' : 'anyOf');
    const parts = (schema.oneOf ?? schema.anyOf).map(item => guard(item, value, defs));
    return schema.oneOf ? `[${parts.join(',\n    ')}].filter(Boolean).length === 1` : `(${parts.join(' || ')})`;
  }
  switch (schema.type) {
    case 'null':
      allow('type');
      return `${value} === null`;
    case 'object': {
      allow('type', 'properties', 'required', 'additionalProperties');
      const fields = Object.entries(schema.properties);
      const optional = fields.filter(([key]) => !schema.required.includes(key));
      if (schema.additionalProperties !== false || !fields.every(([key]) => /^[a-zA-Z]\w*$/.test(key))
        || schema.required.some(key => !Object.hasOwn(schema.properties, key))
        || new Set(schema.required).size !== schema.required.length || (optional.length && defs.action.oneOf.includes(schema))) {
        throw Error('Use closed plugin objects and require every action argument.');
      }
      const count = [schema.required.length, ...optional.map(([key]) => `Number('${key}' in ${value})`)].join(' + ');
      return [
        `typeof ${value} === 'object' && ${value} !== null && !Array.isArray(${value})`,
        `Object.keys(${value}).length === ${count}`,
        ...fields.map(([key, sub]) => {
          const valid = guard(sub, value + '.' + key, defs);
          return schema.required.includes(key) ? `'${key}' in ${value} && ${valid}` : `(!('${key}' in ${value}) || ${valid})`;
        }),
      ].join(' &&\n    ');
    }
    case 'integer':
      allow('type', 'minimum', 'maximum');
      return `typeof ${value} === 'number' && Number.isSafeInteger(${value})` +
        (schema.minimum == null ? '' : ` && ${value} >= ${schema.minimum}`) +
        (schema.maximum == null ? '' : ` && ${value} <= ${schema.maximum}`);
    case 'string':
      allow('type', 'minLength', 'maxLength', 'pattern');
      return `typeof ${value} === 'string'` +
        (schema.minLength == null ? '' : ` && [...${value}].length >= ${schema.minLength}`) +
        (schema.maxLength == null ? '' : ` && [...${value}].length <= ${schema.maxLength}`) +
        (schema.pattern ? ` && ${new RegExp(schema.pattern, 'u')}.test(${value})` : '');
    case 'array':
      allow('type', 'items', 'maxItems');
      return `Array.isArray(${value})` + (schema.maxItems == null ? '' : ` && ${value}.length <= ${schema.maxItems}`)
        + ` && ${value}.every(item => ${guard(schema.items, 'item', defs)})`;
    default: throw Error('Unsupported plugin type: ' + schema.type);
  }
}

function checkText(value, field, name, bytes = false) {
  if (typeof value !== 'string' || !value.trim()) throw Error('Missing plugin ' + name + '.');
  const size = bytes ? Buffer.byteLength(value) : [...value].length;
  if (size < field.minLength || size > field.maxLength) throw Error('Invalid length for plugin ' + name + '.');
}

const schema = JSON.parse(readFileSync(join(directory, 'contract.json'), 'utf8'));
const meta = schema['x-plugin'];
const { id, state, surfaces } = meta;
if ('request' in schema.$defs || 'invocation' in schema.$defs) throw Error('request and invocation are reserved by Vis.');
if (!Object.keys(schema.$defs).every(name => /^[a-zA-Z]\w*$/.test(name))) throw Error('Invalid plugin definition name.');
if (typeof state !== 'string' || !Object.hasOwn(schema.$defs, state) || schema.$defs[state].type !== 'object') {
  throw Error('Expected x-plugin.state to name a state object.');
}
checkText(id, manifestFields.id, 'id');
checkText(schema.title, manifestFields.title, 'title');
checkText(schema.description, manifestFields.description, 'description');
checkText(meta.version, manifestFields.version, 'version', true);
checkText(meta.icon, manifestFields.icon, 'icon');
if (!/^[a-z][a-z0-9]*$/.test(id)) throw Error('Invalid plugin id.');
if (!/^[a-zA-Z0-9-]+$/.test(meta.icon)) throw Error('Invalid plugin icon.');
if (!Array.isArray(surfaces) || !surfaces.includes('sidebar') || surfaces.length > manifestFields.surfaces.maxItems
  || surfaces.some(surface => surface !== 'sidebar' && surface !== 'fullscreen')
  || new Set(surfaces).size !== surfaces.length) throw Error('Invalid plugin surfaces.');

// Specialize the gateway envelope with this plugin's id, state and actions.
const read = {
  description: meta.read, type: 'object', additionalProperties: false,
  properties: { kind: { const: 'read' } }, required: ['kind'],
};
const defs = {
  ...schema.$defs,
  request: { oneOf: [read, { $ref: '#/$defs/action' }] },
  invocation: {
    ...invocation,
    properties: {
      ...invocation.properties, id: { const: id },
      state: { anyOf: [{ $ref: '#/$defs/' + state }, { type: 'null' }] },
      request: { $ref: '#/$defs/request' },
    },
  },
};
const prefix = title(id);
const actions = [read, ...defs.action.oneOf];
if (actions.length > manifestFields.actions.maxItems) throw Error('Too many plugin actions.');
const names = new Set();
const operations = actions.map(row => {
  const kind = row.properties.kind.const;
  checkText(kind, actionFields.kind, 'action name');
  checkText(row.description, actionFields.description, 'action description');
  if (!/^[a-zA-Z]\w*$/.test(kind) || names.has(kind)) throw Error('Invalid or duplicate plugin action: ' + kind);
  names.add(kind);
  const params = row.required.filter(key => key !== 'kind');
  if (params.length > actionFields.params.maxItems) throw Error('Too many plugin parameters.');
  for (const key of params) {
    checkText(key, actionFields.params.items, 'parameter name');
    const field = defs[row.properties[key].$ref?.split('/').pop()] ?? row.properties[key];
    if (field.type !== 'string' && !field.enum?.every(value => typeof value === 'string')) throw Error('Expected string parameter.');
  }
  return { kind, params, description: row.description };
});
if ('grants' in meta) throw Error('Only the gateway owner can set grants.');
if ('network' in meta && !validNetwork(meta.network, [...names])) throw Error('Invalid plugin network rules.');
const manifest = {
  id, title: schema.title, description: schema.description, version: meta.version, icon: meta.icon,
  surfaces, actions: operations,
  network: meta.network,
};
const types = Object.entries(defs).map(([key, field]) => 'export type ' + prefix + title(key) + ' = ' + typeFor(field, prefix) + ';');
const constants = [];
for (const [key, field] of Object.entries(defs)) {
  if (field.enum) constants.push(`export const ${key}s = ${quote(field.enum)} as const;`);
  if (field.maxLength) constants.push(`export const max${title(key)}Length = ${field.maxLength};`);
}
for (const [key, field] of Object.entries(defs[state].properties)) {
  if (field.maxItems) constants.push(`export const max${title(key)} = ${field.maxItems};`);
}
const validators = Object.entries(defs).map(([name, field]) =>
  `export function is${title(name)}(value: unknown): value is ${prefix}${title(name)} {\n  return ${guard(field, 'value', defs)};\n}`);
write('plugin.json', quote(manifest, null, 2));
write('contract.ts', `
${types.join('\n')}

export const manifest = ${quote(manifest, null, 2)} as const;
${constants.join('\n')}

export interface ${prefix}ViewProps {
  state: ${prefix}${title(state)};
  dispatch(action: ${prefix}Action): Promise<void>;
  busy: boolean;
}

${validators.join('\n\n')}`);

async function bundleBackend(name) {
  const entry = join(directory, name + '.entry.ts');
  const source = `import invoke from './${name}.ts'; globalThis.invoke = invoke;`;
  const build = await rolldown({
    cwd: directory, input: entry, platform: 'neutral',
    resolve: { modules: ['node_modules', join(import.meta.dirname, '../node_modules')] },
    transform: { define: { 'process.env.NODE_ENV': '"production"' },
      jsx: { runtime: 'automatic' } },
    plugins: [{
      name: 'vis-sdk-ts-entry',
      resolveId(path) { if (path === entry) return entry; },
      load(path) { if (path === entry) return source; },
    }],
    onLog(level, log, handler) {
      if (log.code === 'UNRESOLVED_IMPORT') throw Error(log.message);
      handler(level, log);
    },
  });
  try {
    const { output } = await build.generate({ format: 'iife', minify: true });
    if (output.length !== 1 || output[0].type !== 'chunk') throw Error('Expected one backend script.');
    checkText(output[0].code, name === 'server' ? packageFields.backend : packageFields.worker, name, true);
    return output[0].code;
  } finally {
    await build.close();
  }
}

const backend = await bundleBackend('server');
const worker = existsSync(join(directory, 'worker.ts')) ? await bundleBackend('worker') : undefined;
const { pluginView } = await import('../../apps/vis-companion/scripts/plugin-view.mjs');
const web = await pluginView(directory, `
  import { mount } from 'vis-sdk-ts/frame';
  import View from './web.tsx';
  import { is${title(state)}, isAction } from './contract.ts';
  mount(View, is${title(state)}, isAction);`);
checkText(web, packageFields.web, 'view', true);
write(id + '.visplugin', quote({ manifest, backend, worker, web }));
