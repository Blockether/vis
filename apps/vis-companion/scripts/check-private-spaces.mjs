// Run after `vite build --mode web`. OBSERVER is the identity-bootstrap lib test
// executable printed by cargo test -p vis-gateway-server --features identity-bootstrap --lib.
// Only use trusted binaries. The observer checks store counters before writing its receipt.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { cp, mkdir, mkdtemp, readFile, readdir, realpath, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { createInterface } from 'node:readline';
import { setTimeout as sleep } from 'node:timers/promises';
import { chromium } from 'playwright';

const [current, prior, observer] = process.argv.slice(2).map((arg) => resolve(arg));
assert(observer, 'usage: node scripts/check-private-spaces.mjs GATEWAY PRIOR_GATEWAY OBSERVER');
const web = await realpath(resolve(import.meta.dirname, '../dist-web'));
const root = await mkdtemp(join(await realpath(tmpdir()), 'vis-companion-upgrade-'));
const fresh = join(root, 'fresh');
const home = join(root, 'home');
const project = join(root, 'project');
const slots = (state) => ['installation.intent', 'identity.sealed', 'activation.pending', 'installation.pins',
  'council-spaces.sqlite'].map((name) => join(state, name));

async function install() {
  await mkdir(project, { mode: 0o700 });
  const runtime = join(home, 'runtimes/toy/1.0.0');
  await mkdir(join(runtime, 'bin'), { recursive: true, mode: 0o700 });
  const fixture = new URL('../../../contract/fixtures/runtime-package.json', import.meta.url);
  const descriptor = JSON.parse(await readFile(fixture, 'utf8')).valid['Session role only'].value;
  descriptor.descriptor_version = 3;
  delete descriptor.protocol_version;
  descriptor.protocols = { session: 2 };
  descriptor.session.state = { format_id: 'fixture', format_version: 1 };
  await writeFile(join(runtime, 'bin/toy'), 'not started in this test');
  await writeFile(join(runtime, 'vis-runtime.json'), JSON.stringify(descriptor));
  await writeFile(join(home, 'config.yml'), JSON.stringify({ providers: [{
    id: 'fixture', base_url: 'http://127.0.0.1:1/v1', api_style: 'openai', models: ['test-model'],
  }] }));
}

async function gateway(binary, port, run, state = home) {
  const observed = binary === observer;
  const receipt = join(project, 'observed');
  const args = observed
    ? ['--ignored', '--exact', 'identity_files::ordinary::worker', '--nocapture']
    : ['gateway', 'start', '--host', '127.0.0.1', '--port', String(port), '--require-token'];
  const child = spawn(binary, args, {
    cwd: project, stdio: ['ignore', 'pipe', 'inherit'],
    env: { HOME: root, TMPDIR: root, VIS_HOME: state, VIS_WEB_DIR: web, VIS_GATEWAY_RESOURCES: root,
      VIS_LOGIN_ENV: '0', VIS_TEST_ORDINARY: observed ? '1' : '0', CI: 'true' },
  });
  const closed = once(child, 'close');
  const lines = createInterface({ input: child.stdout });
  try {
    const origin = await Promise.race([
      new Promise((resolveOrigin, reject) => {
        lines.on('line', (line) => {
          const match = /^vis-agent gateway listening on (http:\/\/127\.0\.0\.1:\d+)$/.exec(line);
          if (match) resolveOrigin(match[1]);
        });
        AbortSignal.timeout(15000).addEventListener('abort', () => reject(new Error('no local banner')));
      }),
      closed.then(() => { throw new Error('gateway exited before startup'); }),
    ]);
    const token = (await readFile(join(state, 'gateway.token'), 'utf8')).trim();
    const protocol = { 'X-Vis-Protocol': '25' };
    const headers = { ...protocol, Authorization: `Bearer ${token}`, 'Content-Type': 'application/json' };
    async function request(path, body) {
      const response = await fetch(origin + path, { method: body ? 'POST' : 'GET', headers,
        body: JSON.stringify(body), redirect: 'error', signal: AbortSignal.timeout(10000) });
      if (!response.ok) throw new Error(`${path}: HTTP ${response.status}`);
      return response.json();
    }
    for (let i = 0; ; i++) {
      const ready = await fetch(`${origin}/readyz`, { headers, signal: AbortSignal.timeout(2000) });
      if (ready.ok) break;
      assert.equal(ready.status, 503);
      assert(i < 100, 'gateway not ready');
      await sleep(50);
    }
    const denied = await fetch(`${origin}/v1/sessions`, { headers: protocol, signal: AbortSignal.timeout(5000) });
    assert.equal(denied.status, 401);
    const wrong = await fetch(`${origin}/v1/sessions`, {
      headers: { ...protocol, Authorization: 'Bearer invalid' }, signal: AbortSignal.timeout(5000),
    });
    assert.equal(wrong.status, 401);
    return await run(origin, request);
  } finally {
    child.kill('SIGTERM');
    const timer = setTimeout(() => child.kill('SIGKILL'), 5000);
    try {
      const [code] = await closed;
      assert.equal(code, 0, 'gateway must shut down cleanly');
      if (observed) {
        assert.equal(await readFile(receipt, 'utf8'), 'done');
        await rm(receipt);
      }
    } finally { clearTimeout(timer); }
  }
}

async function seed(_, request) {
  const { id: project_id } = await request('/v1/projects/actions/ensure', { root: project, name: 'Existing' });
  const { id: group_id } = await request('/v1/session-groups', { project_id, name: 'Original', color: 'blue' });
  const { id } = await request('/v1/sessions', { root: project, project_id, group_id, runtime_id: 'toy', title: 'Kept' });
  return { project_id, group_id, id };
}

async function visit(context, origin, request, first, saved) {
  const page = await context.newPage();
  await page.route('**/*', (route) => new URL(route.request().url()).origin === origin
    ? route.continue() : route.abort());
  page.setDefaultTimeout(12000);
  const dialogs = [];
  page.on('dialog', async (dialog) => {
    dialogs.push(dialog.type());
    await dialog.dismiss();
  });
  try {
    let url = origin;
    if (first) {
      const { code, gateway_id } = await request('/v1/web/launches', {});
      url += `/#${new URLSearchParams({ launch: code, gw: gateway_id })}`;
    }
    const attached = page.waitForResponse((response) =>
      new URL(response.url()).pathname === '/v1/attach' && response.status() === 200);
    const sessions = page.waitForResponse((response) =>
      new URL(response.url()).pathname === '/v1/sessions' && [200, 304].includes(response.status()));
    await Promise.all([attached, sessions, page.goto(url)]);
    await page.getByRole('button', { name: 'Search sessions', exact: true }).waitFor();
    assert.equal(await page.getByRole('dialog').count(), 0);
    assert.equal(await page.getByText(/activate federation|enable federation|store identity keys/i).count(), 0);
    if (!saved) {
      assert.equal(await page.getByRole('group', { name: 'Private Spaces' }).count(), 0);
      return;
    }
    const spaces = page.getByRole('group', { name: 'Private Spaces', exact: true });
    await spaces.getByText('Original', { exact: true }).waitFor();
    const expand = spaces.getByRole('button', { name: 'Expand Original', exact: true });
    if (await expand.isVisible()) await expand.click();
    await spaces.getByText('Kept', { exact: true }).click();
    await page.waitForURL((address) => address.hash.startsWith(`#/s/${saved.id}`));
    await page.goBack();
    await spaces.getByText('Kept', { exact: true }).waitFor();
    const session = await request(`/v1/sessions/${saved.id}`);
    for (const key of Object.keys(saved)) assert.equal(session[key], saved[key]);
  } finally {
    await page.close();
    assert.deepEqual(dialogs, []);
  }
}

try {
  await install();
  await mkdir(fresh, { mode: 0o700 });
  const browser = await chromium.launch();
  try {
    const contexts = await Promise.all([375, 1366].map((width) => browser.newContext({
      viewport: { width, height: 812 }, serviceWorkers: 'block',
    })));
    const browse = async (origin, request, first, saved) => {
      for (const context of contexts) await visit(context, origin, request, first, saved);
    };
    await gateway(observer, 0, (origin, request) => browse(origin, request, true), fresh);
    for (const slot of slots(fresh)) await mkdir(slot);
    const saved = await gateway(prior, 0, seed);
    // Neither executable may upgrade the other one's input.
    const observedHome = join(root, 'observed-home');
    await cp(home, observedHome, { recursive: true, force: false, errorOnExist: true });
    for (const state of [home, observedHome]) {
      for (const slot of slots(state)) await mkdir(slot);
    }
    await gateway(observer, 0, (origin, request) => browse(origin, request, true, saved), observedHome);
    for (const slot of slots(observedHome)) assert.deepEqual(await readdir(slot), []);
    console.log('Companion: observed fresh and unavailable-store launches passed');
    let port = 0;
    for (let attempt = 0; attempt < 3; attempt++) {
      await gateway(current, port, async (origin, request) => {
        port = Number(new URL(origin).port);
        await browse(origin, request, attempt === 0, saved);
      });
      for (const slot of slots(home)) assert.deepEqual(await readdir(slot), []);
      console.log(`Companion: ${prior === current ? 'current' : 'upgrade'}, launch ${attempt + 1}, 375 and 1366 px passed`);
    }
  } finally {
    await browser.close();
  }
} finally {
  await rm(root, { recursive: true, force: true });
}
