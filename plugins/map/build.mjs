import { execFileSync } from 'node:child_process';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { parseArgs } from 'node:util';
import { readCatalog } from './catalog.mjs';
import references from '../../apps/vis-companion/src/design/references.json' with { type: 'json' };
import { opener } from './open.mjs';

const root = resolve(import.meta.dirname, '../..');
const read = path => readFileSync(resolve(root, path), 'utf8');
const src = 'apps/vis-companion/src';
const { values } = parseArgs({ options: {
  out: { type: 'string' }, open: { type: 'boolean' }, stdout: { type: 'boolean' },
} });
if (values.stdout && (values.open || values.out !== undefined)) {
  throw new Error('Use --stdout without --open and --out.');
}
const { catalogJson, routes, signatures, methods } = readCatalog();
process.env.NODE_ENV = 'production';
const { pluginView } = await import('../../apps/vis-companion/scripts/plugin-view.mjs');
const bundle = await pluginView(resolve(root, src, 'design'), "import '@/design/standalone';");
const licenses = ['hanken-grotesk', 'jetbrains-mono'].map(name =>
  read('resources/vis-docs/assets/fonts/LICENSE-' + name + '.txt')).join('\n');
const page = read('plugins/map/index.html')
  .replace('<title></title>', () => '<title>' + references.find(section => section.id === 'sdk').title + '</title>')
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
  console.log(`Vis Plugin SDK · ${routes} routes · ${signatures} typed JSON calls · ${methods} methods\n${target}`);
  if (values.open) {
    const [command, ...args] = opener(target);
    execFileSync(command, args, { stdio: 'inherit', shell: false });
  }
}
