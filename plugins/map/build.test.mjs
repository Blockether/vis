import { execFileSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
import { afterAll, expect, it } from 'vitest';

const root = new URL('../../', import.meta.url);
const json = path => JSON.parse(readFileSync(new URL(path, root), 'utf8'));
const temp = mkdtempSync(join(tmpdir(), 'vis-map-'));
afterAll(() => rmSync(temp, { recursive: true, force: true }));
const file = join(temp, 'with spaces', 'map.html');
execFileSync(process.execPath, ['plugins/map/build.mjs', '--out', file], { cwd: root });
const html = readFileSync(file, 'utf8');
const map = JSON.parse(html.match(/<script type="application\/json" id="catalog">(.+)<\/script>/)[1]);
const gateway = json('contract/schema/gateway.json');
const sdk = json('contract/schema/sdk.json')['x-vis-sdk'];

it('emits only the standalone document on stdout', () => {
  const output = execFileSync(process.execPath, ['plugins/map/build.mjs', '--stdout'],
    { cwd: root, encoding: 'utf8', maxBuffer: 8 * 1024 * 1024 });
  expect(output === html).toBe(true);
});

it('includes every SDK verb and links the generated JSON signatures', () => {
  const keys = gateway['x-vis-routes'].filter(r => r.audience === 'sdk')
    .flatMap(r => Object.keys(r.operations).map(method => method.toUpperCase() + ' ' + r.path));
  expect(map.routes.map(r => r.id).sort()).toEqual(keys.sort());
  const command = map.routes.find(r => r.id === 'POST /v1/plugins/actions/run');
  expect(command).toMatchObject({ security: 'Gateway', ts: { body: 'PluginCommand', response: 'PluginSnapshot' } });
  expect(command.statuses['403'].description).toMatch(/owner/);
  expect(command.client).toBe('post_plugins_run');
  expect(map.routes.find(r => r.response === 'websocket').client).toBeUndefined();
  const represented = map.routes.filter(r => r.response !== 'websocket');
  expect(new Set(represented.map(r => r.client)).size).toBe(represented.length);
  expect(map.schemas.plugin_command.fields.find(f => f.name === 'operation').values).toEqual(map.commands);
  expect(map.routes.find(r => r.response === 'sse').ts).toBeUndefined();
});

it('keeps every operation connected and excludes private or blocked imports', () => {
  expect(map.methods.map(m => m.id)).toEqual(sdk.operations.map(m => m.id));
  const routes = new Set(map.routes.map(r => r.id));
  for (const method of map.methods) {
    for (const id of method.routes) expect(routes.has(id)).toBe(true);
    expect(method.denied).toBe(sdk.host_denied.includes(method.id));
  }
  const pkg = json('package.json');
  expect(map.exports.map(e => e.id)).toEqual(Object.entries(pkg.exports)
    .filter(([, path]) => path).map(([name]) => pkg.name + name.slice(1)));
  expect(map.tools.map(t => t.id)).toEqual(json('plugins/kanban/plugin.json').actions.map(a => 'kanban.' + a.kind));
  expect(map.tools.find(t => t.kind === 'read')).toMatchObject({ tag: 'observation' });
  expect(map.tools.find(t => t.kind === 'move')).toMatchObject({ tag: 'mutation', params: ['id', 'column'] });
});

it('is self-contained and reads the runtime names and Companion themes from the checkout', () => {
  expect(map.runtime).toBe(json('contract/engine/resources/META-INF/vis/distribution.json').runtime);
  expect(map.pins.length).toBeGreaterThan(0);
  expect(html).toContain("default-src 'none'");
  expect(html).toContain("[data-theme='blockether-dark']");
  expect(html).not.toMatch(/<(script|link|img)[^>]+(src|href)=|\/Users\/|--spacing\(/);
});

it('opens one local file argument without a shell on every desktop', async () => {
  const { opener } = await import('./open.mjs');
  const path = join(temp, 'spaces # ; $(echo) & % - map.html');
  const url = pathToFileURL(path).href;
  expect(opener(path, 'darwin')).toEqual(['open', url]);
  expect(opener(path, 'linux')).toEqual(['xdg-open', url]);
  expect(opener(path, 'win32')).toEqual(['rundll32.exe', 'url.dll,FileProtocolHandler', url]);
  expect(() => opener(path, 'unsupported')).toThrow('Unsupported');
});
