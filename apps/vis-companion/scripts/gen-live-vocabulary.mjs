import { readFileSync, writeFileSync } from 'node:fs';

const schema = new URL('../../../packages/vis-contract/resources/vis-contract/schema/view.json', import.meta.url);
const output = new URL('../src/lib/live-vocabulary.generated.ts', import.meta.url);
const { $defs: defs } = JSON.parse(readFileSync(schema, 'utf8'));
const enums = Object.fromEntries([
  'tone', 'log_level', 'placement', 'submission_status', 'link_target', 'alignment',
  'table_order', 'sort_direction',
].map((name) => [name, defs[name].enum]));
enums.image_media = defs.picture.properties.media_type.enum;

const source = [
  '// Generated from view.json. Run npm run gen:live-vocabulary to update.',
  'export const LIVE_VOCABULARY = {',
  ...Object.entries(enums).map(([name, values]) => `  ${name}: ${JSON.stringify(values)},`),
  '} as const;',
  '',
].join('\n');

if (process.argv.includes('--check')) {
  if (readFileSync(output, 'utf8') !== source) {
    console.error('Live vocabulary is out of date. Run npm run gen:live-vocabulary.');
    process.exitCode = 1;
  }
} else {
  writeFileSync(output, source);
}
