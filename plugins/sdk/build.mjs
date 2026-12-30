import { readFileSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { createRequire } from 'node:module';
import { rolldown } from 'rolldown';

if (!process.argv[2]) throw Error('Usage: node sdk/build.mjs <app-directory>');
const directory = resolve(process.argv[2]);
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
    .map(([key, inner]) => key + ': ' + typeFor(inner, prefix) + ';').join(' ') + ' }';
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
      if (schema.additionalProperties !== false || !fields.every(([key]) => schema.required.includes(key) && /^[a-zA-Z]\w*$/.test(key))) {
        throw Error('Use closed plugin objects with required fields.');
      }
      return [
        `typeof ${value} === 'object' && ${value} !== null && !Array.isArray(${value})`,
        `Object.keys(${value}).length === ${fields.length}`,
        ...fields.map(([key, sub]) => `'${key}' in ${value} && ${guard(sub, value + '.' + key, defs)}`),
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

const schema = JSON.parse(readFileSync(join(directory, 'contract.json'), 'utf8'));
const defs = schema.$defs;
const meta = schema['x-plugin'];
const id = defs.invocation.properties.id.const;
if (!/^[a-z][a-z0-9]*$/.test(id)) throw Error('Invalid plugin id.');
const prefix = title(id);
const state = defs.invocation.properties.state.anyOf[0].$ref.split('/').pop();
const operations = [defs.request.oneOf[0], ...defs.action.oneOf].map(row => {
  const kind = row.properties.kind.const;
  const params = row.required.filter(key => key !== 'kind');
  for (const key of params) {
    const field = defs[row.properties[key].$ref?.split('/').pop()] ?? row.properties[key];
    if (field.type !== 'string' && !field.enum?.every(value => typeof value === 'string')) throw Error('Expected string parameter.');
  }
  return { kind, params, description: row.description };
});
const manifest = {
  id, title: schema.title, description: schema.description, version: meta.version, icon: meta.icon,
  surfaces: meta.surfaces, actions: operations,
};
write('plugin.json', quote(manifest, null, 2));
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

async function bundle(name, source) {
  const entry = join(directory, name + '.entry.ts');
  const build = await rolldown({
    cwd: directory, input: entry, platform: name === 'web' ? 'browser' : 'neutral',
    resolve: { modules: ['node_modules', join(import.meta.dirname, '../node_modules')] },
    transform: { define: { 'process.env.NODE_ENV': '"production"' },
      jsx: { runtime: 'automatic' } },
    plugins: [{
      name: 'vis-plugin-entry',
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
    let css = '';
    let script = '';
    for (const item of output) {
      if (item.type === 'chunk' && item.isEntry) script = item.code;
      else if (name === 'web' && item.fileName.endsWith('.css')) css += item.source;
      else throw Error('Unexpected asset: ' + item.fileName);
    }
    const styles = css ? 'const style=document.createElement("style");style.textContent='
      + quote(css) + ';document.head.append(style);' : '';
    if (name === 'backend') return script;
    const license = readFileSync(join(createRequire(import.meta.url).resolve('react/package.json'), '../LICENSE'), 'utf8');
    return '/*! React, React DOM and scheduler\n' + license + '*/\n' + styles + script;
  } finally {
    await build.close();
  }
}

const backend = await bundle('backend', `
  import plugin from './plugin.ts';
  globalThis.invoke = plugin.invoke;`);
const web = await bundle('web', `
  import { mount } from ${quote(join(import.meta.dirname, 'frame.tsx'))};
  import View from './web.tsx';
  import { is${title(state)}, isAction } from './contract.ts';
  mount(View, is${title(state)}, isAction);`);
write(id + '.visplugin', quote({ manifest, backend, web }));
