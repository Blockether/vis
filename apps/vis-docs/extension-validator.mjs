import Ajv2020 from 'ajv/dist/2020.js';
import standaloneCode from 'ajv/dist/standalone/index.js';
import { mkdir, readFile, writeFile } from 'node:fs/promises';

// Workers cannot compile code at runtime. Compile the Vis schema at build time.
const schemaDirectory = new URL(
  '../../packages/vis-contract/resources/vis-contract/schema/',
  import.meta.url,
);
const base = 'https://vis.blockether.com/schema/';
const readSchema = async (name) =>
  JSON.parse(await readFile(new URL(name, schemaDirectory), 'utf8'));
const ajv = new Ajv2020({
  strict: false,
  code: { source: true },
  loadSchema(uri) {
    if (!uri.startsWith(base) || !/^[a-z_-]+\.json$/.test(uri.slice(base.length)))
      throw new Error('Cannot load a schema outside the Vis contract: ' + uri);
    return readSchema(uri.slice(base.length));
  },
});
const extension = await readSchema('extension.json');
const validate = await ajv.compileAsync(extension);
const output = new URL('./.generated/', import.meta.url);
await mkdir(output, { recursive: true });
await writeFile(
  new URL('extension-validator.cjs', output),
  standaloneCode(ajv, validate) +
    '\nmodule.exports.resultSchemaChildren = ' +
    JSON.stringify(extension['x-vis-result-schema-children']) + ';\n',
);
