// Only the ignored companion_private_gateway test owns these pipes.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { fileURLToPath } from 'node:url';
import { chromium, webkit } from 'playwright';
import { build } from 'vite';
import { decode } from './decode-invitation.mjs';

const watchdog = setTimeout(() => { throw new Error('Gateway test timed out'); }, 120_000);
const lines = createInterface({ input: process.stdin })[Symbol.asyncIterator]();
const receive = async () => JSON.parse((await lines.next()).value);
const send = data => process.stdout.write(JSON.stringify(data) + '\n');
const root = fileURLToPath(new URL('../', import.meta.url));
const wasm = readFileSync(new URL('../../../target/wasm32-unknown-unknown/release/examples/browser_join.wasm', import.meta.url));
const decoder = readFileSync(new URL('../node_modules/jsqr/dist/jsQR.js', import.meta.url), 'utf8');
const entry = `
import { createElement } from 'react';
import { createRoot } from 'react-dom/client';
import { Enrollment } from './src/components/Enrollment';
import { connectBrowser } from './src/lib/browser-channel';
window.mount = async function({ scan, link, id, epoch, expiry, scenario }) {
  const module = await WebAssembly.compile(await (await fetch('/join.wasm')).arrayBuffer());
  const lease = new AbortController();
  const prompt = await connectBrowser(scan, {
    scan: link, mode: 'person', gatewayId: new Uint8Array(id), gatewayEpoch: epoch,
    expiresAt: expiry, inviter: 'Alice', machine: 'Test', closed: lease.signal,
    active: () => Date.now() < expiry,
    async begin(...args) {
      const doc = await window.exchange(args);
      if (scenario === 'disconnect') lease.abort();
      return doc;
    },
    async apply(...args) {
      const receipt = await window.exchange(args);
      if (scenario === 'lost-reply') lease.abort();
      return receipt;
    },
  }, module);
  if (!prompt) throw new Error('Invalid prompt');
  createRoot(document.querySelector('main')).render(createElement(Enrollment, { prompt, onClose() {} }));
};`;
const input = root + 'private-entry.jsx';
const bundle = await build({
  root, configFile: false, logLevel: 'silent', publicDir: false, envFile: false,
  resolve: { alias: { '@': root + 'src' } },
  plugins: [{ name: 'private-test', resolveId: id => id === input ? id : null, load: id => id === input ? entry : null }],
  build: { write: false, rolldownOptions: { input } },
});
const script = bundle.output.find(item => item.isEntry)?.code;
assert.ok(script);

async function run(engine) {
  const browser = await engine.launch();
  try {
    const context = await browser.newContext({ serviceWorkers: 'block' });
    const page = await context.newPage();
    const origin = 'https://join.invalid/';
    let unexpected = false;
    await page.route('**/*', route => {
      const url = route.request().url();
      if (url === origin) return route.fulfill({ contentType: 'text/html', body: '<!doctype html><main></main>' });
      if (url === origin + 'join.wasm') return route.fulfill({ contentType: 'application/wasm', body: wasm });
      unexpected = true;
      return route.abort();
    });
    let calls, scenario;
    await page.exposeFunction('exchange', async args => {
      calls++;
      if (calls === 2 && scenario === 'bad-proof') args.reverse();
      send(args);
      return receive();
    });
    for (const expected of ['disconnect', 'bad-proof', 'bad-receipt', 'lost-reply', 'decline', 'approve', 'new-pair', 'old-approval']) {
      const [name, id, epoch, expiry, link, modules] = await receive();
      assert.equal(name, expected);
      scenario = name;
      calls = 0;
      await page.goto(origin);
      if (name === 'new-pair') {
        await page.evaluate(() => new Promise((resolve, reject) => {
          const request = indexedDB.deleteDatabase('vis-browser-identity');
          request.onsuccess = () => resolve();
          request.onerror = request.onblocked = () => reject(new Error('Cannot clear identity'));
        }));
      }
      await page.addScriptTag({ content: decoder });
      await page.addScriptTag({ content: script, type: 'module' });
      const scan = await decode(page, modules);
      await page.evaluate(data => window.mount(data), { scan, link, id, epoch, expiry, scenario: name });
      const join = page.getByRole('button', { name: 'Join' });
      assert.ok(await join.isDisabled());
      assert.equal(calls, 0);
      await page.getByRole('checkbox').click();
      await join.click();
      const qr = page.getByRole('img', { name: 'Approval QR code' });
      if (['approve', 'decline', 'new-pair', 'old-approval'].includes(name)) {
        await qr.waitFor();
        assert.match(await page.getByRole('status').innerText(), /Waiting for approval/);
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
        send(result);
      } else {
        await page.getByRole('alert').waitFor();
        assert.equal(await qr.count(), 0);
        send(null);
      }
      assert.equal(calls, name === 'disconnect' ? 1 : 2);
      assert.equal(unexpected, false);
    }
  } finally {
    await browser.close();
  }
}
for (const engine of [chromium, webkit]) await run(engine);
clearTimeout(watchdog);
