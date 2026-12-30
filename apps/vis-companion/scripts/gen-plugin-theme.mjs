import { properties } from '../src/design/properties.ts';
import { globSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';

const read = path => readFileSync(new URL(path, import.meta.url), 'utf8');
const { web_brand_theme: brand } = JSON.parse(read('../../../contract/schema/gateway.json')).$defs;
const color = new RegExp(brand.properties.colors.propertyNames.pattern);
const own = globSync('src/{components,scenes}/*/*.css', { cwd: new URL('../', import.meta.url) }).map(file => read('../' + file));
const roles = properties(read('../src/tokens.css'), read('../src/lib/themes.generated.css'), ...own);
for (const role of roles) {
  if (role.startsWith('--palette-') && !color.test(role.replace('--palette-', '--vis-color-'))) throw new Error('Invalid gateway theme role: ' + role);
}

// Only names travel with the SDK. Theme, brand and device density resolve in the host.
const source = [
  '// Generated from the public CSS roles of Companion. Run npm run gen:plugin-theme to update.',
  'export const themeProperties = [',
  roles.sort().map(role => "  '" + role + "',").join('\n'),
  '] as const;',
  'export type ThemeProperty = typeof themeProperties[number];',
  '',
].join('\n');
const output = new URL('../../../plugins/sdk/theme.generated.ts', import.meta.url);
if (process.argv.includes('--check')) {
  if (readFileSync(output, 'utf8') !== source) {
    console.error('Plugin theme roles are out of date. Run npm run gen:plugin-theme.');
    process.exitCode = 1;
  }
} else {
  mkdirSync(new URL('.', output), { recursive: true });
  writeFileSync(output, source);
}
