import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';

const read = path => readFileSync(new URL(path, import.meta.url), 'utf8');
const { web_brand_theme: brand } = JSON.parse(read('../../../contract/schema/gateway.json')).$defs;
const color = new RegExp(brand.properties.colors.propertyNames.pattern);
const roles = new Set();
for (const path of ['../src/tokens.css', '../src/lib/themes.generated.css']) {
  const css = read(path).replace(/\/\*[\s\S]*?\*\//g, '');
  for (const [, role] of css.matchAll(/--vis-([\w-]+)\s*:/g)) {
    if (role.startsWith('color-') && !color.test('--vis-' + role)) {
      throw new Error('Invalid gateway theme role: ' + role);
    }
    roles.add(role);
  }
}

// Only names travel with the SDK. Theme, brand and device density resolve in the host.
const source = [
  '// Generated from the public CSS roles of Companion. Run npm run gen:plugin-theme to update.',
  'export type ThemeProperty =',
  [...roles].sort().map(role => "  | '--vis-" + role + "'").join('\n') + ';',
  '',
].join('\n');
const output = new URL('../src/plugins/sdk/theme.generated.ts', import.meta.url);
if (process.argv.includes('--check')) {
  if (readFileSync(output, 'utf8') !== source) {
    console.error('Plugin theme roles are out of date. Run npm run gen:plugin-theme.');
    process.exitCode = 1;
  }
} else {
  mkdirSync(new URL('.', output), { recursive: true });
  writeFileSync(output, source);
}
