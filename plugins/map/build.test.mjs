import { execFileSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
import { fireEvent, within } from '@testing-library/dom';
import { JSDOM } from 'jsdom';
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

it('emits only the standalone document on stdout', { timeout: 20_000 }, () => {
  const output = execFileSync(process.execPath, ['plugins/map/build.mjs', '--stdout'],
    { cwd: root, encoding: 'utf8', maxBuffer: 8 * 1024 * 1024 });
  expect(output === html).toBe(true);
});

it('includes every SDK verb and links the generated JSON signatures', () => {
  const keys = gateway['x-vis-routes'].filter(r => r.audience === 'sdk')
    .flatMap(r => Object.keys(r.operations).map(method => method.toUpperCase() + ' ' + r.path));
  expect(map.routes.map(r => r.id).sort()).toEqual(keys.sort());
  expect(keys.some(key => /\/v1\/(?:sessions\/:sid\/)?apps(?:\/|$)/.test(key))).toBe(false);
  expect(keys.some(key => /\/(?:extensions\/reload|client-extensions|app-launchers)$/.test(key))).toBe(false);
  expect(keys).toContain('POST /v1/views/live/:view-id/close');
  expect(keys).toContain('POST /v1/sessions/:sid/views/launch');
  expect(keys).toContain('GET /v1/sessions/:sid/views/launchers');
  expect(keys).toContain('PUT /v1/sessions/:sid/client-plugins');
  expect(keys).toContain('POST /v1/plugins/reload');
  expect(map.routes.some(route => ['Apps', 'Extensions'].includes(route.section))).toBe(false);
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
});

it('preserves the shared project tool order and its named arguments', () => {
  expect(map.session.calls.map(call => call.name)).toEqual([
    'check', 'run_tests', 'format', 'repl_start', 'repl_eval', 'repl_status', 'repl_stop',
  ]);
  expect(map.session.alias).toBe('js');
  expect(map.session.calls[1].params.map(param => param.name)).toEqual(['paths', 'keyword', 'timeout', 'cwd']);
  expect(map.session.calls.find(call => call.name === 'repl_eval').params[0]).toMatchObject({ name: 'code', required: true });
});

it('shows one shared panel action with real bindings and a local install command', { timeout: 20_000 }, async () => {
  expect(map.example).toMatchObject({ id: 'notice', kind: 'set', param: 'text', maxLength: 200 });
  expect(html.includes('CapacitorStorage.')).toBe(false);
  const { window } = new JSDOM(html, {
    url: pathToFileURL(file).href + '#flows/overview',
    runScripts: 'dangerously', pretendToBeVisual: true,
    beforeParse(window) {
      window.HTMLElement.prototype.scrollIntoView = () => {};
      window.matchMedia = () => ({ matches: false, addEventListener() {}, removeEventListener() {} });
      window.ResizeObserver = class { observe() {} disconnect() {} unobserve() {} };
    },
  });
  try {
    const page = within(window.document.body);
    const field = await page.findByLabelText('Notice text');
    expect(page.getByLabelText('Search Plugin API sections')).toBeDefined();
    expect(page.getByLabelText('Plugin API navigation')).toBeDefined();
    expect(page.getByRole('heading', { name: 'Plugin SDK' })).toBeDefined();
    expect(page.getByRole('radio', { name: 'Plugin API', checked: true })).toBeDefined();
    expect(page.getByLabelText('Theme')).toBeDefined();
    expect(window.document.getElementById('root').textContent).not.toMatch(/kanban|contract draft/i);
    const root = window.document.getElementById('root');
    expect(root.textContent).toContain('vis-agent plugin install ./example.visplugin --trust');
    expect(root.textContent).toContain('vis-agent plugin install https://example.org/notice.json --trust');
    expect(root.textContent).not.toMatch(/\/v1\/|:view-id|--panel|SDK methods|Language support/i);
    expect(page.getByRole('link', { name: 'Installation guide' }).href).toBe('https://vis.blockether.com/plugin-packages.html');
    const guides = [...window.document.querySelectorAll('article a')].filter(a => a.href.startsWith('https:')).map(a => a.href);
    for (const page of ['extending', 'plugin-design', 'plugin-development', 'plugin-api', 'plugin-troubleshooting']) {
      expect(guides).toContain(`https://vis.blockether.com/${page}.html`);
    }
    const nav = within(window.document.querySelector('nav'));
    for (const topic of ['Attachment', 'View', 'Session']) {
      expect(nav.getByRole('heading', { name: topic })).toBeDefined();
    }
    for (const item of map.methods) {
      const link = window.document.querySelector(`nav a[href="#methods/${encodeURIComponent(item.id)}"]`);
      expect(link?.textContent).toBe(item.id);
    }
    fireEvent.input(field, { target: { value: 'Ship "now"' } });
    const value = JSON.stringify('Ship "now"');
    await page.findByText(`await notice.set(text=${value})`);
    expect(page.getByText(`@(notice/set ${value})`)).toBeDefined();
    expect(page.getByText(`await dispatch({ kind: "set", text: ${value} })`)).toBeDefined();
    expect(page.getByText(JSON.stringify({ kind: 'set', text: 'Ship "now"' }))).toBeDefined();
    fireEvent.click(nav.getByText('notice.read()'));
    expect(await page.findByText('await notice.read()')).toBeDefined();
    expect(page.getByText('@(notice/read)')).toBeDefined();
    expect(page.getByText('const { text, revision } = state;')).toBeDefined();
    expect(root.textContent).not.toContain('dispatch(');
    fireEvent.click(nav.getByText('notice.set(text)'));
    await page.findByLabelText('Notice text');
    fireEvent.click(page.getByText('Review permissions'));
    fireEvent.click(await page.findByText('Match action'));
    expect(await page.findByText(/without approval/)).toBeDefined();
    const filter = page.getByLabelText('Search Plugin API sections');
    for (const language of [map.runtime, ...map.pins.map(p => p.name), 'TypeScript']) {
      fireEvent.input(filter, { target: { value: language } });
      await page.findByText('Shared calls');
      expect([...window.document.querySelectorAll('nav a')].map(a => a.textContent))
        .toEqual(['notice.set(text)', 'notice.read()', 'Shared calls', ...map.session.calls.map(call => call.name)]);
    }
    fireEvent.click(page.getByText('check'));
    expect(await page.findByText('await js.check(cwd=".")')).toBeDefined();
    expect(page.getByText('@(js/check {:cwd "."})')).toBeDefined();
    expect(page.getByText(/TypeScript is the project/)).toBeDefined();
    const route = map.routes.find(item => item.extension);
    for (const query of [route.id, ':view-id', 'post_plugins_run']) {
      fireEvent.input(filter, { target: { value: query } });
      expect(await page.findByText('No matching sections')).toBeDefined();
    }
    fireEvent.click(page.getByText('HTTP'));
    const http = await page.findByLabelText('Search HTTP sections');
    expect(window.document.querySelectorAll('nav a').length).toBe(map.routes.length + 1);
    fireEvent.input(http, { target: { value: '/v1/apps' } });
    expect(await page.findByText('No matching sections')).toBeDefined();
    fireEvent.input(http, { target: { value: route.id } });
    fireEvent.click(await page.findByText(route.id));
    expect(await page.findByText('Plugin access')).toBeDefined();
    expect(page.getByText(route.extension)).toBeDefined();
    fireEvent.click(page.getByRole('radio', { name: 'Plugin API' }));
    await page.findByLabelText('Notice text');
    expect(root.textContent).not.toMatch(/\/v1\/|:view-id/);
    window.history.back();
    await page.findByText('Plugin access');
    window.history.forward();
    await page.findByLabelText('Notice text');
  } finally {
    window.close();
  }
});

it('is self-contained and reads the runtime names and Companion themes from the checkout', () => {
  expect(map.runtime).toBe(json('contract/engine/resources/META-INF/vis/distribution.json').runtime);
  expect(map.pins.length).toBeGreaterThan(0);
  expect(html).toContain("default-src 'none'");
  expect(html.includes('blockether-dark')).toBe(true);
  expect(html.includes('data:image/png;base64,')).toBe(true);
  expect(html.includes('data:font/woff2;base64,')).toBe(true);
  expect(/<(script|link|img)[^>]+(src|href)=|\/Users\//.test(html)).toBe(false);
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
