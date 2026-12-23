// Pipes carry test setup and simulated camera scans, never the enrollment POSTs.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { fileURLToPath } from 'node:url';
import { chromium, webkit } from 'playwright';
import { build } from 'vite';
import tailwindcss from '@tailwindcss/vite';
import { companionBuildInfo } from './build-info.ts';
import { decode } from './decode-invitation.mjs';

const watchdog = setTimeout(() => { throw new Error('Gateway test timed out'); }, 120_000);
const lines = createInterface({ input: process.stdin })[Symbol.asyncIterator]();
const receive = async () => JSON.parse((await lines.next()).value);
const send = data => process.stdout.write(JSON.stringify(data) + '\n');
const origin = await receive();
assert.match(origin, /^http:\/\/127\.0\.0\.1:[0-9]+\/$/);
const root = fileURLToPath(new URL('../', import.meta.url));
const wasm = readFileSync(new URL('../../../target/wasm32-unknown-unknown/release/examples/browser_join.wasm', import.meta.url));
const decoder = readFileSync(new URL('../node_modules/jsqr/dist/jsQR.js', import.meta.url), 'utf8');
const privateLabel = 'local-only-machine-label';
const entry = `
import './src/index.css';
import { personalWorkspace } from './src/lib/personal-workspace';
import { App } from './src/App';
import { createElement } from 'react';
import { createRoot } from 'react-dom/client';
import { connectBrowser } from './src/lib/browser-channel';
import { enrollOwner, browserLogin } from './src/lib/browser-join';
import { getActiveUrl, getPrimaryUrl, loadConnections, saveConnections, setActiveUrl, setPrimaryUrl } from './src/lib/storage';
window.saved = loadConnections;
window.remember = async connections => {
  await saveConnections(connections);
  await setPrimaryUrl(connections[0].url);
  await setActiveUrl(connections[1].url);
};
window.selection = async () => [await getPrimaryUrl(), await getActiveUrl()];
window.activate = async function([id, epoch, key]) {
  const module = await WebAssembly.compile(await (await fetch('/join.wasm')).arrayBuffer());
  const lease = new AbortController();
  const channel = { gatewayId: new Uint8Array(id), gatewayEpoch: epoch, closed: lease.signal };
  await enrollOwner(module, channel, async args => {
    const response = await fetch('/exchange', {
      method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
      signal: lease.signal, cache: 'no-store',
      headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + key },
      body: JSON.stringify(args),
    });
    if (!response.ok) throw new Error('Rejected');
    const [value, next] = await response.json();
    key = next;
    return value;
  });
};
let activeLogin;
window.login = async function({ id, epoch, doc, key, owner, guest }) {
  activeLogin?.abort();
  const lease = new AbortController();
  activeLogin = lease;
  window.addEventListener('pagehide', () => lease.abort(), { once: true, signal: lease.signal });
  lease.signal.addEventListener('abort', () => { window.sessionIds = []; }, { once: true });
  const module = await WebAssembly.compile(await (await fetch('/join.wasm')).arrayBuffer());
  lease.signal.throwIfAborted();
  const channel = { gatewayId: new Uint8Array(id), gatewayEpoch: epoch, closed: lease.signal };
  const wrong = channel.gatewayId.slice();
  wrong[0] ^= 1;
  for (const [port, input] of [
    [{ ...channel, gatewayId: wrong }, doc],
    [{ ...channel, gatewayEpoch: epoch + 1 }, doc],
    [{ ...channel, closed: AbortSignal.abort() }, doc],
    [channel, doc.replace('interactive', 'automation')],
    [channel, doc.replace('browser', 'native')],
    [channel, doc.replace('false', 'true')],
    [channel, doc + ' '],
  ]) {
    const denied = await browserLogin(module, port, input).then(() => false, () => true);
    if (!denied) throw new Error('Wrong challenge signed');
  }
  const proof = await browserLogin(module, channel, doc);
  const response = await fetch('/exchange', {
    method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
    signal: lease.signal, cache: 'no-store',
    headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + key },
    body: proof,
  });
  if (!response.ok) throw new Error('Login failed');
  const project = await response.json();
  if (project === true) return null;
  lease.signal.throwIfAborted();
  const root = createRoot(document.querySelector('main'));
  lease.signal.addEventListener('abort', () => root.unmount(), { once: true });
  function access(data) {
    let token = data.next;
    delete data.next;
    let probesDone = false;
    let privateChecked = false;
    const requestOnce = async body => {
      const current = token;
      if (!current) throw new Error('Closed');
      token = null;
      const response = await fetch('/exchange', {
        method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
        signal: lease.signal, cache: 'no-store',
        headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + current },
        body: JSON.stringify(body),
      });
      if (!response.ok) throw new Error('Project request failed');
      const reply = await response.json();
      if (body.project && !body.action && !body.history) {
        const updated = owner ? reply?.value : reply;
        if (!updated) throw new Error('Session unavailable');
        token = reply.next;
        delete updated.next;
        return updated;
      }
      if (body.open || body.ask) {
        token = reply.next;
        delete reply.next;
        if (body.open && Object.keys(reply).sort().join() === 'attachment,delivery,expires_at,openId,sessions') return reply;
        if (Object.keys(reply).join() !== 'text' || typeof reply.text !== 'string') throw new Error('Invalid attachment');
        return reply.text;
      }
      const { value, next } = reply;
      token = next;
      if (!value) throw new Error('Unavailable');
      if (!owner && body.action?.save && !privateChecked) {
        privateChecked = true;
        const { project } = body;
        const path = value.saved;
        await expectDenials([
          { project, action: { preview: { path, selection: '0'.repeat(32) } } },
          { project, action: { preview: { path: './' + path } } },
          { project, action: { save: { ...body.action.save, path } } },
          [project, { save: { text: 'extra', format: 'markdown' } }],
        ]);
      }
      if (!owner && !guest && body.discover && value.shared && !probesDone) {
        probesDone = true;
        await probeAccess(value.shared);
      }
      return value;
    };
    // The test transport rotates its single ticket with each response.
    // Wait for that response before a quick return to the session list.
    let ready = Promise.resolve();
    const exchange = body => {
      const result = ready.then(() => requestOnce(body));
      ready = result.then(() => undefined, () => undefined);
      return result;
    };
    // Exercise server checks independently of the UI allowlist.
    async function probeAccess({ project, selection }) {
      const preview = { path: 'report.txt', selection };
      await expectDenials([
        { project: 'aaaaaaaa-bbbb-4ccc-8ddd-eeeeeeeeeeee', action: { preview } },
        { project, action: { preview: { ...preview, selection: '0'.repeat(32) } } },
        { project, action: { preview: { ...preview, path: '../report.txt' } } },
        { project, action: { preview: { ...preview, path: 'missing.txt' } } },
        { project, action: { preview: { ...preview, unexpected: true } } },
      ]);
    }
    async function expectDenials(requests) {
      for (const body of requests) {
        const reply = await requestOnce(body);
        if (reply?.denied !== true || Object.keys(reply).length !== 1) throw new Error('Unexpected file response');
      }
    }
    return personalWorkspace(data, { role: guest === true ? 'Guest' : owner === true ? 'Owner' : 'Member', signal: lease.signal, exchange });
  }
  const workspace = access(project);
  const onChange = page => { window.sessionIds = page?.sessions.map(session => session.id) ?? []; };
  onChange(workspace);
  root.render(createElement(App, { identity: { workspace, onChange } }));
  return workspace.id;
};
window.people = function(ticket) {
  const lease = new AbortController();
  window.addEventListener('pagehide', () => lease.abort(), { once: true, signal: lease.signal });
  async function exchange(body) {
    const key = ticket;
    ticket = null;
    if (!key) throw new Error('Already used');
    const reply = await fetch('/exchange', {
      method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error', cache: 'no-store', signal: lease.signal,
      headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + key },
      body: JSON.stringify(body),
    });
    if (!reply.ok) throw new Error('Unavailable');
    const result = await reply.json();
    ticket = result.next;
    return result;
  }
  const hex = bytes => bytes.map(byte => byte.toString(16).padStart(2, '0')).join('');
  const access = {
    machine: 'Test',
    issue: () => exchange({ invite: 'member' }),
    async scan(code) {
      const { human, client, request, role, surface, name } = await exchange(code);
      return { human: hex(human), client: hex(client), request: hex(request), role, surface, name };
    },
    decide: (request, allow) => exchange([request.match(/../g).map(pair => parseInt(pair, 16)), allow]),
  };
  createRoot(document.querySelector('main')).render(createElement(App, { people: { access, signal: lease.signal } }));
};
window.mount = async function({ link, id, epoch, expiry, scenario, ticket }) {
  const module = await WebAssembly.compile(await (await fetch('/join.wasm')).arrayBuffer());
  const lease = new AbortController();
  const post = (key, args) => fetch('/exchange', {
    method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error',
    signal: lease.signal, cache: 'no-store',
    headers: { 'Content-Type': 'application/json', Authorization: 'Bearer ' + key },
    body: JSON.stringify(args),
  });
  const exchange = async (key, args) => {
    try {
      const response = await post(key, args);
      if (!response.ok) throw new Error('Rejected');
      return await response.json();
    } catch (error) {
      lease.abort();
      throw error;
    }
  };
  async function rejected(key) {
    const response = await post(key, []);
    await response.arrayBuffer();
    return response.status === 403;
  }
  let next;
  const onInvite = (scan, signal) => {
    signal.addEventListener('abort', () => lease.abort(), { once: true });
    return connectBrowser(scan, {
      scan: link, mode: 'person', gatewayId: new Uint8Array(id), gatewayEpoch: epoch,
      expiresAt: expiry, inviter: 'Alice', machine: 'Test', closed: lease.signal,
      active: () => Date.now() < expiry,
      async begin(...args) {
        if (scenario === 'approve' && !await rejected('invalid')) throw new Error('Accepted invalid ticket');
        const [doc, key] = await exchange(ticket, args);
        next = key;
        return doc;
      },
      async apply(...args) {
        if (scenario === 'approve' && !await rejected(ticket)) throw new Error('Accepted spent ticket');
        if (scenario === 'bad-proof') [args[0], args[1]] = [args[1], args[0]];
        if (scenario === 'bad-profile') args[2] = 'Mallory';
        return exchange(next, args);
      },
    }, module, '');
  };
  window.addEventListener('pagehide', () => lease.abort(), { once: true, signal: lease.signal });
  createRoot(document.querySelector('main')).render(createElement(App, { onInvite }));
};`;
const input = root + 'private-entry.jsx';
const info = companionBuildInfo();
const bundle = await build({
  define: {
    __VIS_APP_VERSION__: JSON.stringify(JSON.parse(readFileSync(root + 'package.json', 'utf8')).version),
    __VIS_APP_BUILD_NUMBER__: JSON.stringify(info.buildNumber),
    __VIS_APP_BUILD_COMMIT__: JSON.stringify(info.commit),
  },
  root, configFile: false, logLevel: 'silent', publicDir: false, envFile: false,
  resolve: { alias: { '@': root + 'src' } },
  plugins: [tailwindcss(), { name: 'private-test', resolveId: id => id === input ? id : null, load: id => id === input ? entry : null }],
  build: { write: false, rolldownOptions: { input, output: { codeSplitting: false } } },
});
const script = bundle.output.find(item => item.isEntry)?.code;
assert.ok(script);
const styles = bundle.output.find(item => item.fileName.endsWith('.css'))?.source;
assert.ok(styles);
const fonts = new Map(bundle.output.filter(item => item.type === 'asset' && item.fileName.endsWith('.woff2'))
  .map(item => [new URL(item.fileName, origin).href, item.source]));

// Feed the other phone's rendered QR pixels through the web camera path.
async function pointAt(target, image) {
  const frame = await image.evaluate(svg => ({
    side: svg.viewBox.baseVal.width,
    path: svg.querySelector('path').getAttribute('d'),
  }));
  await target.evaluate(({ side, path }) => {
    const canvas = document.createElement('canvas');
    canvas.width = canvas.height = side * 5;
    const ctx = canvas.getContext('2d');
    ctx.scale(5, 5);
    const paint = () => {
      ctx.fillStyle = 'white';
      ctx.fillRect(0, 0, side, side);
      ctx.fillStyle = 'black';
      ctx.fill(new Path2D(path));
    };
    Object.defineProperty(navigator, 'mediaDevices', { value: { getUserMedia: async () => {
      const stream = canvas.captureStream(10);
      window.camera = stream;
      const timer = setInterval(() => stream.active ? paint() : clearInterval(timer), 100);
      paint();
      return stream;
    } } });
  }, frame);
}

// Exact reads an unreachable saved gateway may receive while another invitation is open.
const offlineProbes = new Map([
  ['/healthz', /^$/],
  ['/v1/capabilities', /^$/],
  ['/v1/admin/status', /^$/],
  ['/v1/proxy', /^$/],
  ['/v1/attach', /^\?fleet=true&app_patches=elided&app_opens=summary$/],
  ['/v1/sessions', /^\?order=recent&limit=\d+$/],
  ['/v1/apps', /^\?summary=true$/],
]);

async function run(engine) {
  const browser = await engine.launch();
  try {
    const context = await browser.newContext({
      serviceWorkers: 'block', isMobile: true, hasTouch: true,
      viewport: engine === webkit ? { width: 375, height: 812 } : { width: 1280, height: 800 },
    });
    const page = await context.newPage();
    const separate = await browser.newContext({
      serviceWorkers: 'block', isMobile: true, hasTouch: true, viewport: { width: 390, height: 844 },
    });
    const alice = await separate.newPage();
    const existing = [
      { url: 'https://primary.invalid', label: privateLabel, token: privateLabel + '-one' },
      { url: 'https://current.invalid', label: privateLabel + '-two', token: privateLabel + '-two' },
    ];
    const saved = engine === webkit ? existing.map(conn => ({ ...conn, alts: [conn.url] })) : [];
    const checkSaved = async () => {
      assert.deepEqual(await page.evaluate(() => window.saved()), saved);
      assert.deepEqual(await page.evaluate(() => window.selection()), saved.length ? saved.map(c => c.url) : [null, null]);
    };
    const load = async (target = page, identity = false) => {
      if (identity) await target.addStyleTag({ content: styles });
      await target.addScriptTag({ content: script, type: 'module' });
      await target.waitForFunction(() => typeof window.saved === 'function');
    };
    const press = locator => locator.tap();
    let denied, dropped;
    page.on('requestfailed', request => { if (request.url() === origin + 'exchange') dropped++; });
    page.on('response', response => { if (response.status() === 403) denied++; });
    let calls;
    let unexpected = false;
    let probes = 0;
    const secrets = new Set();
    // Invitation data in any encoding a client could plausibly put in a URL or header.
    const protect = (link, id, ticket) => {
      const bytes = Buffer.from(id);
      const values = [link, link?.split('#')[1], ticket, bytes.toString('hex'), bytes.toString('base64'), bytes.toString('base64url')];
      for (const value of values) if (typeof value === 'string' && value.length >= 8) secrets.add(value.toLowerCase());
    };
    const probeAllowed = (request, endpoint, conn) => {
      const headers = request.headers();
      const text = (request.url() + JSON.stringify(headers)).toLowerCase();
      const seen = [text, decodeURIComponent(text)];
      return request.method() === 'GET' && request.postDataBuffer() === null &&
        !endpoint.username && !endpoint.password && !endpoint.hash &&
        offlineProbes.get(endpoint.pathname)?.test(endpoint.search) === true &&
        (headers.authorization === undefined || headers.authorization === 'Bearer ' + conn.token) &&
        !seen.some(value => /invite|vis:/.test(value) || [...secrets].some(secret => value.includes(secret)));
    };
    for (const target of [page, alice]) target.on('websocket', () => { unexpected = true; });
    let ownerCalls = 0;
    for (const target of [page, alice]) await target.route('**/*', route => {
      const url = route.request().url();
      if (url === origin) return route.fulfill({ contentType: 'text/html', body: '<!doctype html><meta name="viewport" content="width=device-width"><main id="root"></main>' });
      if (route.request().resourceType() === 'font' && fonts.has(url)) {
        return route.fulfill({ contentType: 'font/woff2', body: Buffer.from(fonts.get(url)) });
      }
      // A returning user may have offline gateways. Never send these probes to the network.
      const endpoint = new URL(url);
      const offline = target === page && saved.find(conn => conn.url === endpoint.origin);
      if (offline && probeAllowed(route.request(), endpoint, offline)) {
        probes++;
        return route.abort();
      }
      if (url === origin + 'join.wasm') return route.fulfill({ contentType: 'application/wasm', body: wasm });
      if (url === origin + 'exchange' && route.request().method() === 'POST') {
        const request = route.request();
        if (request.postDataBuffer()?.includes(privateLabel) || JSON.stringify(request.headers()).includes(privateLabel)) {
          unexpected = true;
          return route.abort();
        }
        if (target === alice) ownerCalls++;
        else calls++;
        return route.continue();
      }
      console.error('Unexpected browser resource', route.request().resourceType(), route.request().method(), offline ? 'offline' : 'other',
        /^\/v1\/[a-z-]+$/.test(endpoint.pathname) ? endpoint.pathname : 'other');
      unexpected = true;
      return route.abort();
    });
    const activation = await receive();
    await alice.goto(origin);
    await load(alice);
    await alice.evaluate(data => window.activate(data), activation);
    assert.equal(ownerCalls, 2);
    for (const expected of ['disconnect', 'bad-proof', 'bad-profile', 'bad-receipt', 'lost-reply', 'decline', 'approve', 'new-pair', 'old-approval', 'guest']) {
      let reviewedHuman;
      const interactive = expected === 'approve' || expected === 'decline';
      if (interactive) {
        const ownerTicket = await receive();
        await alice.goto(origin);
        await load(alice, true);
        await alice.evaluate(key => window.people(key), ownerTicket);
        await press(alice.getByRole('button', { name: 'People', exact: true }));
        await alice.getByRole('button', { name: 'Invite person' }).waitFor({ timeout: 5000 });
        assert.equal(await alice.getByRole('img', { name: 'Invitation QR code' }).count(), 0);
        await press(alice.getByRole('button', { name: 'Invite person' }));
      }
      const [name, id, epoch, expiry, link, modules, ticket] = await receive();
      protect(link, id, ticket);
      denied = dropped = 0;
      assert.equal(name, expected);
      calls = 0;
      await page.goto(origin);
      if (name === 'new-pair' || name === 'guest') {
        await page.evaluate(() => new Promise((resolve, reject) => {
          const request = indexedDB.deleteDatabase('vis-browser-identity');
          request.onsuccess = () => resolve();
          request.onerror = request.onblocked = () => reject(new Error('Cannot clear identity'));
        }));
      }
      await page.addScriptTag({ content: decoder });
      await load(page, true);
      if (name === 'disconnect' && saved.length) await page.evaluate(data => window.remember(data), saved);
      await checkSaved();
      const scan = interactive ? null : await decode(page, modules);
      await page.evaluate(data => window.mount(data), { link, id, epoch, expiry, ticket, scenario: name });
      const settings = page.getByRole('dialog', { name: 'Settings' });
      await settings.waitFor({ timeout: 8000 });
      if (saved.length) await press(settings.getByRole('button', { name: 'Add machine', exact: true }));
      const invitation = settings.getByRole('region', { name: 'Invitation' });
      if (interactive) {
        await pointAt(page, alice.getByRole('img', { name: 'Invitation QR code' }));
        await press(page.getByRole('button', { name: 'Scan QR' }));
        await page.getByText('Alice', { exact: true }).waitFor();
        assert.equal(await page.evaluate(() => window.camera.active), false);
      } else {
        await page.getByLabel('Pairing link or machine address').fill(scan);
        await press(page.getByRole('button', { name: 'Review invitation' }));
      }
      await checkSaved();
      const join = page.getByRole('button', { name: 'Join' });
      assert.ok(await join.isDisabled());
      if (name === 'approve') await page.getByLabel('Display name (optional)').fill('Bob');
      assert.equal(calls, 0);
      await press(invitation.getByRole('checkbox'));
      await press(join);
      const qr = page.getByRole('img', { name: 'Approval QR code' });
      if (['approve', 'decline', 'new-pair', 'old-approval', 'guest'].includes(name)) {
        await qr.waitFor();
        assert.match(await invitation.getByRole('status').innerText(), /Waiting for approval/);
        const result = await qr.evaluate(svg => {
          const canvas = document.createElement('canvas');
          canvas.width = canvas.height = 225;
          const ctx = canvas.getContext('2d');
          ctx.fillStyle = 'white';
          ctx.fillRect(0, 0, 225, 225);
          ctx.scale(5, 5);
          ctx.fillStyle = 'black';
          ctx.fill(new Path2D(svg.querySelector('path').getAttribute('d')));
          return window.jsQR(ctx.getImageData(0, 0, 225, 225).data, 225, 225).data;
        });
        assert.ok(!result.includes(privateLabel));
        if (interactive) {
          await pointAt(alice, qr);
          await press(alice.getByRole('button', { name: 'Scan return QR' }));
          await alice.getByText('Join request · Browser · Member').waitFor();
          await alice.getByText(name === 'approve' ? 'Bob' : 'Not provided', { exact: true }).waitFor();
          assert.equal(await alice.evaluate(() => window.camera.active), false);
          await checkSaved();
          assert.equal(await page.getByText('Personal', { exact: true }).count(), 0);
          await alice.getByText('Technical details', { exact: true }).click();
          reviewedHuman = await alice.locator('details dd').first().innerText();
          assert.match(reviewedHuman, /^[a-f0-9]{64}$/);
          const approve = name === 'approve';
          await press(alice.getByRole('button', { name: approve ? 'Approve' : 'Decline' }));
          await alice.getByText(approve ? 'Member added' : 'Request declined').waitFor();
          const members = alice.getByRole('list', { name: 'Members' });
          if (approve) {
            const row = members.getByRole('listitem');
            await row.getByText('Bob', { exact: true }).waitFor();
            await row.getByText('Member · Browser', { exact: true }).waitFor();
          } else {
            assert.equal(await members.count(), 0);
          }
          assert.equal(await alice.getByRole('button', { name: 'Approve' }).count(), 0);
        } else send(result);
      } else {
        await invitation.getByRole('alert').waitFor();
        assert.equal(await qr.count(), 0);
        send(null);
      }
      assert.equal(calls, name === 'approve' ? 4 : name === 'disconnect' ? 1 : 2);
      assert.equal(denied, name === 'approve' ? 2 : 0);
      assert.equal(dropped, ['disconnect', 'lost-reply'].includes(name) ? 1 : 0, engine.name() + ':' + name);
      assert.equal(await page.getByText('Personal', { exact: true }).count(), 0);
      if (name === 'guest') {
        const [doc, key] = await receive();
        await page.goto(origin);
        await load(page, true);
        assert.equal(await page.evaluate(data => window.login(data), { id, epoch, doc, key, guest: true }), null);
        const area = page.getByRole('region', { name: 'Shared attachments' });
        const discover = area.getByRole('button', { name: 'Check shared projects' });
        await press(discover);
        await area.getByText('No shared projects').waitFor();
        assert.equal(await page.getByRole('button').count(), 1);
        assert.equal(await page.getByText(/Personal|Analytics|Alice|report.txt/).count(), 0);
        await press(discover);
        await area.getByText('Owner · Alice · Read only').waitFor();
        const report = area.getByRole('button', { name: 'Analytics / report.txt' });
        await press(report);
        await press(area.getByRole('button', { name: 'Open report.txt' }));
        await page.getByText('42', { exact: true }).waitFor();
        await press(page.getByRole('button', { name: 'Close report.txt' }));
        await press(report);
        await area.getByText('Shared project access lost').waitFor();
        assert.equal(await page.getByText(/Personal|Analytics|Alice|report.txt/).count(), 0);
        assert.equal(await page.getByRole('button').count(), 1);
        await press(discover);
        await area.getByText('No shared projects').waitFor();
      }
      if (name === 'approve') {
        let personal, session, ownerProject, ownerSession;
        const ownerTitles = ['Budget', 'Private plans', 'Report review'];
        const personalRows = view => view.getByRole('list', { name: 'Personal sessions' }).getByRole('listitem');
        const checkTitles = async (view, expected) => {
          const rows = personalRows(view);
          assert.deepEqual((await rows.allTextContents()).sort(), [...expected].sort());
          for (const row of await rows.all()) assert.ok(await row.isVisible());
        };
        const history = async (view, title, text) => {
          await press(personalRows(view).getByRole('button', { name: title, exact: true }));
          const region = view.getByRole('region', { name: 'Session history' });
          await region.getByRole('heading', { name: title, exact: true }).waitFor();
          await region.getByText(text, { exact: true }).waitFor();
          if (view === alice) {
            const row = region.locator('[data-turn-id]').filter({ hasText: text });
            await row.getByText('Previous week: 35 activations.', { exact: true }).waitFor();
          }
          assert.equal(await view.getByText(/PRIVATE_RAW_CANARY/).count(), 0);
          await press(region.getByRole('button', { name: 'Back to Personal' }));
          await region.waitFor({ state: 'detached' });
        };
        const privateHistory = async () => {
          await history(alice, 'Report review', 'Compare weekly activations');
          assert.equal(await page.getByText(/Compare weekly activations|Previous week: 35 activations|PRIVATE_RAW_CANARY/).count(), 0);
        };
        const loginOwner = async () => {
          const [doc, key, owner] = await receive();
          assert.equal(owner, true);
          await alice.goto(origin);
          await load(alice, true);
          const project = await alice.evaluate(data => window.login(data), { id, epoch, doc, key, owner });
          await alice.getByText(/^3 sessions$/i).waitFor();
          assert.deepEqual(await alice.evaluate(() => window.saved()), []);
          await checkTitles(alice, ownerTitles);
          const sid = await alice.evaluate(() => window.sessionIds);
          assert.equal(new Set(sid).size, 3);
          if (!ownerProject) {
            ownerProject = project;
            ownerSession = sid;
          }
          assert.equal(project, ownerProject);
          assert.deepEqual(sid, ownerSession);
          if (session) {
            assert.equal(await alice.getByText('Selected Reports').count(), 0);
            await press(alice.getByRole('button', { name: 'Choose host folder' }));
            await press(alice.getByRole('button', { name: /^Reports\// }));
            await press(alice.getByRole('button', { name: 'Use folder /Reports' }));
            await alice.getByText('Selected Reports', { exact: true }).waitFor();
            assert.equal(await page.getByText(/Reports|Choose host folder/).count(), 0);
            await history(page, 'Untitled session', 'No messages yet');
            await press(alice.getByRole('button', { name: 'People', exact: true }));
            const members = alice.getByRole('region', { name: 'Gateway members' });
            const choose = name => members.getByRole('button', { name, exact: true }).click();
            const row = members.getByRole('listitem');
            await row.getByText('Bob', { exact: true }).waitFor();
            await row.getByText('Member · Browser', { exact: true }).waitFor();
            await choose('Remove access');
            await row.getByText(reviewedHuman, { exact: true }).waitFor();
            await row.getByText(/immediately on all devices.*Projects and files will be kept/).waitFor();
            await choose('Cancel');
            assert.equal(await row.getByRole('button', { name: 'Confirm removal' }).count(), 0);
            await choose('Remove access');
            await row.getByText(reviewedHuman, { exact: true }).waitFor();
            await choose('Confirm removal');
            await members.getByText('Bob removed', { exact: true }).waitFor();
            assert.equal(await members.getByRole('listitem').count(), 0);
            await press(page.getByRole('button', { name: 'New session on Personal' }));
            await page.getByText('Session unavailable', { exact: true }).waitFor();
            assert.deepEqual(await page.evaluate(() => window.sessionIds), []);
            await checkTitles(page, []);
            await checkTitles(alice, ownerTitles);
            assert.equal(await page.getByText('Personal', { exact: true }).count(), 0);
            await alice.getByText(/^3 sessions$/i).waitFor();
            await privateHistory();
            await alice.getByRole('button', { name: 'New session on Personal' }).click();
            await alice.getByText(/^4 sessions$/i).waitFor();
            await checkTitles(alice, [...ownerTitles, 'Untitled session']);
            const updated = new Set(await alice.evaluate(() => window.sessionIds));
            assert.equal(updated.size, 4);
            assert.ok(ownerSession.every(id => updated.has(id)));
            assert.ok(!updated.has(session));
          }
          send(true);
        };
        for (let i = 0; i < 4; i++) {
          if (i === 2) await loginOwner();
          const [doc, key] = await receive();
          await page.goto(origin);
          await load(page, true);
          const project = await page.evaluate(data => window.login(data), { id, epoch, doc, key });
          await checkSaved();
          if (i < 2) {
            assert.equal(project, null);
          } else {
            await page.getByText('Personal', { exact: true }).waitFor();
            if (i === 2) {
              personal = project;
              await page.getByText(/^0 sessions$/i).waitFor();
              await checkTitles(page, []);
              await page.getByRole('button', { name: 'New session on Personal' }).click();
            }
            await page.getByText(/^1 session$/i).waitFor();
            await checkTitles(page, ['Untitled session']);
            assert.equal(await page.getByText(/Budget|Private plans|Report review/).count(), 0);
            if (i === 2) {
              await history(page, 'Untitled session', 'No messages yet');
              const notes = page.getByRole('region', { name: 'Personal attachments' });
              const inspect = async (name, value) => {
                await press(notes.getByRole('button', { name: 'Open ' + name, exact: true }));
                await page.getByText(value, { exact: true }).waitFor();
                await press(page.getByRole('button', { name: 'Close ' + name, exact: true }));
              };
              const activations = 'Account activations: 42 (35 + 7)';
              const inspectReview = async () => {
                const chip = notes.getByRole('button', { name: /^Open result-.*\.md$/ });
                const name = (await chip.getAttribute('aria-label')).slice(5);
                await inspect(name, activations);
                return name;
              };
              const save = async text => {
                await press(notes.getByRole('button', { name: 'Attach', exact: true }));
                await press(notes.getByRole('button', { name: 'Markdown', exact: true }));
                await notes.getByRole('textbox', { name: 'Markdown' }).fill(text);
                await press(notes.getByRole('button', { name: 'Save Markdown attachment' }));
                await notes.getByText('Attachment saved', { exact: true }).waitFor();
              };
              const report = notes.getByRole('button', { name: 'Analytics / report.txt' });
              await save('Private draft');
              const discover = notes.getByRole('button', { name: 'Check shared projects' });
              assert.equal(await page.getByText(/Analytics|baseline.txt|report.txt/).count(), 0);
              await press(discover);
              await notes.getByText('No shared projects', { exact: true }).waitFor();
              const folders = { name: 'Choose host folder', exact: true };
              assert.equal(await page.getByRole('button', folders).count(), 0);
              await press(alice.getByRole('button', folders));
              await press(alice.getByRole('button', { name: /^Reports\// }));
              await press(alice.getByRole('button', { name: 'Use folder /Reports', exact: true }));
              await alice.getByText('Selected Reports', { exact: true }).waitFor();
              assert.equal(await page.getByText(/Reports/).count(), 0);
              await press(alice.getByRole('button', folders));
              await alice.getByText('Host folders unavailable', { exact: true }).waitFor();
              assert.equal(await alice.getByText(/Reports/).count(), 0);

              const sharing = alice.getByRole('region', { name: 'Project sharing' });
              const manage = name => sharing.getByRole('button', { name, exact: true }).click();
              const projectAction = async name => {
                await manage('Actions for Analytics');
                await press(alice.getByRole('menuitem', { name, exact: true }));
              };
              await projectAction('Manage sharing');
              await manage('Share read-only with Bob');
              await sharing.getByText('Shared read-only with Bob', { exact: true }).waitFor();
              await press(discover);
              const baseline = notes.getByRole('button', { name: 'Analytics / baseline.txt' });
              const filter = notes.getByLabel('Filter shared files');
              await baseline.waitFor();
              await report.waitFor();
              const beforeFilter = calls;
              await filter.fill('base');
              assert.equal(await report.count(), 0);
              assert.equal(calls, beforeFilter);
              await press(baseline);
              await inspect('baseline.txt', '35');
              await filter.fill('');
              await press(report);
              await notes.getByText('Owner · Alice · Read only', { exact: true }).waitFor();
              await inspect('report.txt', '42');
              const download = notes.getByRole('button', { name: 'Download report.txt', exact: true });
              const downloads = [];
              page.on('download', item => downloads.push(item));
              const [item] = await Promise.all([page.waitForEvent('download'), press(download)]);
              assert.equal(item.suggestedFilename(), 'report.txt');
              assert.equal(readFileSync(await item.path(), 'utf8'), '42');
              await save('Account activations: 42 (35 + 7)');
              const council = alice.getByRole('region', { name: 'Council' });
              const openAttachment = council.getByRole('button', { name: 'Open shared attachment' });
              for (const accept of [false, true]) {
                assert.equal(await openAttachment.count(), 0);
                assert.equal(await notes.getByRole('button', { name: 'Review for Alice' }).count(), 0);
                await press(notes.getByRole('button', { name: 'Invite Alice to Council' }));
                await notes.getByText('Invitation sent', { exact: true }).waitFor();
                await council.getByRole('button', { name: 'Check invitations' }).click();
                await council.getByText('Bob', { exact: true }).waitFor();
                const join = council.getByRole('button', { name: 'Join Council' });
                assert.ok(await join.isDisabled());
                if (accept) {
                  await council.getByRole('checkbox', { name: 'Private plans' }).waitFor();
                  await council.getByRole('checkbox', { name: 'Report review' }).click();
                  await council.getByRole('checkbox', { name: 'User activation analysis' }).click();
                  assert.equal(await join.isDisabled(), false);
                }
                assert.equal(await page.getByText(/Budget|Private plans|Report review|User activation analysis/).count(), 0);
                await council.getByRole('button', { name: accept ? 'Join Council' : 'Decline' }).click();
                if (accept) await council.getByRole('button', { name: 'Shared Space Report' }).waitFor();
                else await council.getByText('Invitation declined', { exact: true }).waitFor();
                await press(notes.getByRole('button', { name: 'Check invitation' }));
                if (!accept) await notes.getByText('Invitation declined', { exact: true }).waitFor();
              }
              for (const unlink of [true, false]) {
                await council.getByRole('button', { name: 'Manage sessions' }).click();
                for (const name of ['Report review', 'User activation analysis']) {
                  const box = council.getByRole('checkbox', { name });
                  assert.equal(await box.isChecked(), unlink);
                  await box.click();
                }
                assert.equal(await council.getByRole('checkbox', { name: 'Private plans' }).isChecked(), false);
                await council.getByRole('button', { name: 'Save sessions' }).click();
                if (unlink) {
                  await council.getByText('No sessions linked').waitFor();
                  assert.equal(await council.getByRole('button', { name: 'Open Report from session' }).count(), 0);
                } else await council.getByRole('group', { name: 'User activation analysis' }).waitFor();
              }
              await press(notes.getByRole('button', { name: 'Review for Alice' }));
              await inspectReview();
              const allow = notes.getByRole('checkbox', { name: 'Allow one report check' });
              assert.equal(await allow.isChecked(), false);
              await press(allow);
              await press(notes.getByRole('button', { name: 'Cancel' }));
              await press(notes.getByRole('button', { name: 'Review for Alice' }));
              const reviewed = await inspectReview();
              assert.equal(await allow.isChecked(), false);
              await press(allow);
              await press(notes.getByRole('button', { name: 'Send to Alice' }));
              await notes.getByText('Sent to Alice', { exact: true }).waitFor();
              assert.equal(await alice.getByText('Account activations: 42 (35 + 7)', { exact: true }).count(), 0);
              const recent = council.getByRole('button', { name: 'Shared Space Report' });
              const shortcut = council.getByRole('group',{ name: 'User activation analysis' }).getByRole('button', { name: 'Open Report from session' });
              assert.equal(await council.getByRole('button',{name:'Open Report from session'}).count(),2);
              assert.equal(await council.getByText('Private plans').count(),0);
              await recent.click();
              await openAttachment.waitFor();
              await council.getByRole('button', { name: 'Back to sessions' }).click();
              await shortcut.click();
              await openAttachment.click();
              await council.getByRole('button', { name: 'Open ' + reviewed }).click();
              await alice.getByText('Account activations: 42 (35 + 7)', { exact: true }).waitFor();
              await alice.getByRole('button', { name: /^Close result-.*\.md$/ }).click();
              const direct = council.getByRole('region', { name: 'Direct check' });
              assert.equal(await page.getByRole('button', { name: 'Check result' }).count(), 0);
              await press(notes.getByRole('button', { name: 'Revoke report check' }));
              await notes.getByText('Report check revoked', { exact: true }).waitFor();
              await direct.getByRole('button', { name: 'Check result' }).click();
              await council.getByText('Check unavailable').waitFor();
              await council.getByRole('button', { name: 'Attach to Report review', exact: true }).waitFor();
              await press(notes.getByRole('button', { name: 'Review for Alice' }));
              const renewed = await inspectReview();
              assert.equal(await allow.isChecked(), false);
              await press(allow);
              await press(notes.getByRole('button', { name: 'Send to Alice' }));
              await notes.getByText('Sent to Alice', { exact: true }).waitFor();
              await council.getByRole('button', { name: 'Back to sessions' }).click();
              await shortcut.click();
              await openAttachment.click();
              await council.getByRole('button', { name: 'Open ' + renewed }).waitFor();
              await direct.getByRole('button', { name: 'Check result' }).click();
              await direct.getByText('Check complete').waitFor();
              await direct.getByRole('button', { name: 'Activity' }).click();
              await direct.getByText('42 activations', { exact: true }).waitFor();
              await direct.getByText('0 model calls', { exact: true }).waitFor();
              const attach = council.getByRole('button', { name: 'Attach to Report review', exact: true });
              const ask = council.getByRole('button', { name: 'Send to agent', exact: true });
              await attach.click();
              assert.equal(await alice.evaluate(() => document.documentElement.scrollWidth <= innerWidth), true);
              const selected = council.getByRole('region', { name: 'Report review' });
              await selected.getByText('Previous week: 35 activations.', { exact: true }).waitFor();
              assert.equal(await ask.isEnabled(), false);
              const editor = council.getByRole('textbox', { name: 'Message to agent' });
              await editor.fill('Summarize the activation count.');
              assert.equal(await editor.getAttribute('contenteditable'), 'true');
              await selected.getByRole('button', { name: 'Preview ' + renewed }).click();
              await alice.getByText('Account activations: 42 (35 + 7)', { exact: true }).waitFor();
              await alice.getByRole('button', { name: /^Close result-.*\.md$/ }).click();
              const back = council.getByRole('button', { name: 'Back to attachment' });
              await back.click();
              assert.equal(await council.getByRole('button',{ name: 'Attach to Private plans' }).count(),0);
              await council.getByRole('button',{ name: 'Attach to User activation analysis' }).click();
              assert.equal(await editor.evaluate(node => node.value), '');
              assert.equal(await council.getByText('Previous week: 35 activations.', { exact: true }).count(), 0);
              await editor.fill('How many accounts were activated?');
              assert.equal(await council.getByLabel('Agent reply').count(), 0);
              await ask.click();
              await council.getByText('42 accounts were activated.', { exact: true }).waitFor();
              assert.equal(await ask.count(), 0);
              await back.click();
              await council.getByRole('button', { name: 'Resume Report review' }).click();
              await selected.getByText('Compare weekly activations', { exact: true }).waitFor();
              assert.equal(await editor.evaluate(node => node.value), 'Summarize the activation count.');
              assert.equal(await council.getByLabel('Agent reply').count(), 0);
              await ask.click();
              await council.getByText('The report shows 42 activations.', { exact: true }).waitFor();
              assert.equal(await page.getByText(/42 accounts were activated|The report shows 42 activations|Summarize the activation count/).count(), 0);
              await council.getByRole('button', { name: 'Back to sessions' }).click();
              await recent.click();
              await council.getByText('Space unavailable').waitFor();
              assert.equal(await shortcut.count(), 0);
              assert.equal(await recent.count(), 0);
              await privateHistory();
              await projectAction('Stop sharing with Bob');
              await manage('Cancel');
              await projectAction('Stop sharing with Bob');
              await manage('Confirm stop sharing');
              await sharing.getByText('Stopped sharing with Bob', { exact: true }).waitFor();
              await manage('Share read-only with Bob');
              await sharing.getByText('Shared read-only with Bob', { exact: true }).waitFor();
              await press(download);
              await notes.getByText('Shared project access lost', { exact: true }).waitFor();
              assert.equal(await download.count(), 0);
              assert.equal(await notes.getByText(/Analytics|baseline.txt|report.txt|Owner · Alice/).count(), 0);
              await press(notes.getByRole('button', { name: 'Return to Personal' }));
              assert.equal(await report.count(), 0);
              assert.equal(await baseline.count(), 0);
              assert.equal(await filter.count(), 0);
              await press(discover);
              await press(report);
              await inspect('report.txt', '42');
              await projectAction('Stop sharing with Bob');
              await manage('Confirm stop sharing');
              await sharing.getByText('Stopped sharing with Bob', { exact: true }).waitFor();
              await press(report);
              await notes.getByText('Shared project access lost', { exact: true }).waitFor();
              await press(notes.getByRole('button', { name: 'Return to Personal' }));
              await press(discover);
              await notes.getByText('No shared projects', { exact: true }).waitFor();
              assert.equal(await page.getByText(/Analytics|baseline.txt|report.txt/).count(), 0);
              await press(notes.getByRole('button', { name: 'Open saved attachment' }));
              await inspect('attachment.md', activations);
              await save('Still private');
              const newProject = { name: 'New private project', exact: true };
              assert.equal(await page.getByRole('button', newProject).count(), 0);
              await press(alice.getByRole('button', newProject));
              await alice.getByRole('textbox', { name: 'Project name' }).fill('Monthly analysis');
              await press(alice.getByRole('button', { name: 'Create project', exact: true }));
              await alice.getByText('Private project created', { exact: true }).waitFor();
              await alice.getByText('Monthly analysis', { exact: true }).waitFor();
              assert.equal(await page.getByText('Monthly analysis').count(), 0);
              assert.equal(downloads.length, 1);
              assert.notEqual(personal, ownerProject);
              assert.equal(await council.getByText('Account activations: 42 (35 + 7)', { exact: true }).count(), 0);
              assert.equal(await alice.getByText(/Still private|Private draft|baseline.txt|report.txt/).count(), 0);
            }
            const ids = await page.evaluate(() => window.sessionIds);
            assert.equal(ids.length, 1);
            if (i === 2) session = ids[0];
            assert.equal(ids[0], session);
            assert.equal(project, personal);
            send(true);
          }
        }
        await loginOwner();
        assert.ok(!new Set(ownerSession).has(session));
        // Two additional reads open and resume the selected Personal transcript.
        assert.equal(ownerCalls, 45);
        assert.equal(calls, 47);
      }
      await checkSaved();
      assert.equal(unexpected, false);
      assert.equal(probes > 0, saved.length > 0);
    }
  } finally {
    await browser.close();
  }
}
for (const engine of [chromium, webkit]) await run(engine);
clearTimeout(watchdog);
