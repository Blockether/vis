// Only the ignored Rust rehearsal starts this process. No HTTP listener.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { fileURLToPath } from 'node:url';
import tailwind from '@tailwindcss/vite';
import { chromium, webkit } from 'playwright';
import { build } from 'vite';

const root = fileURLToPath(new URL('../', import.meta.url));
const origin = 'https://localhost/';
const lines = createInterface({ input: process.stdin });
const replies = lines[Symbol.asyncIterator]();
const wasm = readFileSync(new URL('../../../target/wasm32-unknown-unknown/release/examples/browser_join.wasm', import.meta.url));
// Keep the app's type scale and controls without bundling any font files.
const systemFonts = {
  name: 'enrollment-system-fonts', enforce: 'pre',
  load(id) {
    if (id !== root + 'src/index.css') return null;
    const type = readFileSync(root + 'src/typography.css', 'utf8').replace(/^@import ['"]@fontsource.*;$/gm, '');
    return readFileSync(id, 'utf8').replace("@import './typography.css';", () => type);
  },
};
const bundle = await build({
  root, configFile: false, publicDir: false, envFile: false, logLevel: 'silent',
  resolve: { alias: { '@': root + 'src' } }, plugins: [systemFonts, tailwind()],
  build: { write: false, rolldownOptions: { input: root + 'scripts/enrollment-preview.jsx' } },
});
const script = bundle.output.find(item => item.isEntry)?.fileName;
const css = bundle.output.find(item => item.fileName.endsWith('.css'))?.fileName;
assert.ok(script && css, 'Missing preview assets');
const html = `<!doctype html><html lang="en" data-theme="blockether-light" data-host="web">
<meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>Companion · Enrollment simulation</title>
<link rel="stylesheet" href="/${css}">
<style>
#preview {height:100%; overflow:auto; background:var(--vis-color-bg); color:var(--vis-color-fg)}
.sandbox {max-width:60rem; margin:auto; padding:clamp(1rem,4vw,3rem); display:grid; gap:1.25rem}
.sandbox header,.actions {display:flex; flex-wrap:wrap; gap:.75rem; align-items:center}
.sandbox header {position:sticky; top:0; z-index:1; background:var(--vis-color-bg); padding-block:.6rem; border-bottom:1px solid; justify-content:space-between}
.sandbox h1 {font-size:clamp(1.25rem,3vw,1.8rem); line-height:1.2}
.panels {display:grid; grid-template-columns:repeat(auto-fit,minmax(min(100%,21rem),1fr)); gap:1rem}
.panels article {border:1px solid var(--vis-color-code-border); padding:1rem; display:flex; flex-direction:column; gap:1rem; align-items:flex-start; min-width:0; scroll-margin-top:5rem}
.panels h2 {font-weight:600}
.panels canvas {max-width:100%; height:auto}
.panels details,.panels p,.panels dl {max-width:100%; overflow-wrap:anywhere}
.panels summary {cursor:pointer}
.panels dt {text-transform:capitalize}
.panels dd {font: .8rem/1.35 monospace; overflow-wrap:anywhere; margin-bottom:.6rem}
</style><div id="preview"></div><script type="module" src="/${script}"></script></html>`;

async function check(page, simulation) {
  const click = name => page.getByRole('button', { name, exact: true }).click();
  const person = page.getByLabel('Your display name (optional)', { exact: true });
  const machine = page.getByLabel('Gateway name (optional)', { exact: true });
  assert.equal(await person.inputValue(), 'Alice');
  assert.equal(await machine.inputValue(), 'Studio');
  let previous;
  let saved = '';
  const create = page.getByRole('button', { name: 'New invitation' });
  for (const [field, invalid] of [[person, '\u200b'], [person, '\u2800'], [machine, '\u0301'], [machine, '\u0345'], [machine, 'AB\u202e']]) {
    const before = await field.inputValue();
    await field.fill(invalid);
    assert.ok(await create.isDisabled());
    assert.equal(await field.getAttribute('aria-invalid'), 'true');
    assert.ok(await page.getByRole('alert').isVisible());
    await field.fill(before);
    assert.ok(await create.isEnabled());
  }
  const rejectPrevious = () => assert.rejects(
    page.evaluate(approve => window.exchange({ approve }), previous), /Expired or invalid request/);
  for (const [width, choice] of [[320, 'Close'], [320, 'Replay'], [320, 'Decline'], [960, 'Approve']]) {
    await page.setViewportSize({ width, height: 760 });
    const [who, where] = {
      Close: ['Alice', 'Studio'], Replay: ['', 'Warszawa'], Decline: ['Łucja', ''], Approve: ['<Zoë>', 'Home & Work'],
    }[choice];
    if (choice === 'Decline') assert.equal(await person.inputValue(), '');
    if (choice === 'Approve') assert.equal(await machine.inputValue(), '');
    await person.fill(who);
    await machine.fill(where);
    assert.ok(await page.evaluate(() => document.querySelector('#preview').scrollWidth <= innerWidth));
    await click('New invitation');
    await click('Scan invitation');
    assert.ok(await page.getByRole('button', { name: 'Join' }).isDisabled());
    const gateway = where || 'Name not provided';
    assert.equal(await page.locator('#bob section h2 bdi').textContent(), gateway);
    assert.equal(await page.locator('#bob [role=status] bdi').textContent(), who || 'Name not provided');
    const field = page.getByLabel('Display name (optional)', { exact: true });
    assert.equal(await field.inputValue(), saved);
    const name = { Close: 'Bob', Replay: 'Bob', Decline: '   ', Approve: '<Bob & Zoë>' }[choice];
    await field.fill(name);
    saved = name.trim();
    assert.equal(simulation.sent, undefined);
    await page.getByRole('checkbox').click();
    await click('Join');
    await click('Scan response');
    assert.equal(simulation.sent, saved || null);
    await page.getByText('Technical details').waitFor();
    assert.deepEqual(await page.locator('#alice bdi').allTextContents(), [saved || 'Not provided', gateway]);
    assert.equal(await page.locator('details').getAttribute('open'), null);
    await page.getByText('Technical details').click();
    assert.ok(await page.evaluate(() => document.querySelector('#preview').scrollWidth <= innerWidth));
    if (choice === 'Replay') {
      await rejectPrevious();
      await click('Close');
      continue;
    }
    const digest = await page.locator('dt').filter({ hasText: 'request' }).evaluate(node => node.nextElementSibling.textContent);
    previous = Array.from(Buffer.from(digest, 'hex'));
    assert.equal(previous.length, 32);
    await click(choice);
    if (choice === 'Close') {
      await page.getByRole('button', { name: 'New invitation' }).waitFor();
      await rejectPrevious();
      continue;
    }
    for (const id of ['alice', 'bob']) await page.locator('#' + id).getByText(choice + 'd').waitFor();
    assert.equal(await page.getByRole('img').count(), 0);
    console.error(`${width}px: ${choice} passed`);
  }
  for (const mutation of ['swap', 'rename', 'strip', 'replay']) {
    simulation.mutation = mutation;
    await click('New invitation');
    await click('Scan invitation');
    await page.locator('#alice').getByText('Request failed or expired').waitFor();
    assert.equal(await page.getByRole('checkbox').count(), 0);
  }
  simulation.mutation = null;
  for (const change of ['rename', 'strip', 'replay']) {
    simulation.change = change;
    simulation.rejected = false;
    await click('New invitation');
    await click('Scan invitation');
    await page.getByRole('checkbox').click();
    await click('Join');
    await page.getByRole('alert').waitFor();
    assert.equal(simulation.rejected, true);
    assert.equal(await page.getByRole('button', { name: 'Scan response' }).count(), 0);
    await click('Close');
  }
  await click('New invitation');
  await click('Scan invitation');
  await click('Not now');
  simulation.checkExpiry = true;
  await click('New invitation');
  await page.getByText('Invitation expired', { exact: true }).first().waitFor({ timeout: 70000 });
  assert.equal(simulation.expiredRejected, true);
  await click('New invitation');
  await page.getByRole('button', { name: 'Scan invitation' }).waitFor();
}

async function run(engine, test) {
  const browser = await engine.launch({ headless: test });
  try {
    const context = await browser.newContext({ serviceWorkers: 'block', viewport: null });
    await context.route('**/*', route => {
      const url = route.request().url();
      if (url === origin) return route.fulfill({ contentType: 'text/html', body: html });
      if (url === origin + 'join.wasm') return route.fulfill({ contentType: 'application/wasm', body: wasm });
      const item = bundle.output.find(file => url === origin + file.fileName);
      if (!item) return route.abort();
      const contentType = item.isEntry ? 'text/javascript' : item.fileName === css ? 'text/css' : 'font/woff2';
      return route.fulfill({ contentType, body: Buffer.from(item.code ?? item.source) });
    });
    const page = await context.newPage();
    const simulation = {};
    let queue = Promise.resolve();
    await page.exposeBinding('exchange', async ({ frame }, action) => {
      if (frame !== page.mainFrame() || frame.url() !== origin) throw new Error('Invalid channel');
      // A cancellation waits for any in-flight proof before clearing its result.
      const reply = queue.then(async () => {
        if (test && action.invite) simulation.sent = undefined;
        if (test && action.read) {
          const [, person, machine] = action.read;
          if (simulation.mutation === 'swap') action.read.splice(1, 2, machine, person);
          if (simulation.mutation === 'rename') person.name = 'Other';
          if (simulation.mutation === 'strip') machine.name = null;
          if (simulation.mutation === 'replay') action.read[1] = simulation.oldPerson;
          if (!simulation.mutation) simulation.oldPerson = person;
        }
        if (test && Array.isArray(action.apply)) {
          simulation.sent = action.apply[2];
          if (simulation.change === 'rename') action.apply[2] = 'Mallory';
          if (simulation.change === 'strip') action.apply[2] = null;
          if (simulation.change === 'replay') action.apply[3] = simulation.previous;
          if (!simulation.change) simulation.previous = action.apply[3];
        }
        // Try the exact signed scan after expiry, before UI cancellation can
        // invalidate the slot. The gateway must deny even without the timer.
        if (test && action === 'cancel' && simulation.lateScan) {
          await new Promise(resolve => setTimeout(resolve, 50));
          process.stdout.write(JSON.stringify(simulation.lateScan) + '\n');
          simulation.expiredRejected = JSON.parse((await replies.next()).value) === null;
          simulation.lateScan = null;
        }
        process.stdout.write(JSON.stringify(action) + '\n');
        const result = JSON.parse((await replies.next()).value);
        if (test && action.invite && simulation.checkExpiry) {
          simulation.lateScan = { read: [result.link, ...result.labels] };
          simulation.checkExpiry = false;
        }
        if (test && Array.isArray(action.apply)) simulation.rejected = result === null;
        if (result === null) throw new Error('Expired or invalid request');
        return result;
      });
      queue = reply.catch(() => {});
      return reply;
    });
    page.on('pageerror', error => console.error(error.message));
    await page.goto(origin);
    await page.getByRole('button', { name: 'New invitation' }).waitFor();
    // A reload must not reattach to an outstanding owner decision.
    page.on('framenavigated', frame => {
      if (frame === page.mainFrame()) void page.close();
    });
    if (test) {
      await check(page, simulation);
      console.error(`${engine.name()}: decline, approve, dismiss, expiry and retry passed`);
    } else {
      console.error('Close the simulation window to finish.');
      await page.waitForEvent('close', { timeout: 0 });
    }
  } finally { await browser.close(); }
}
const test = process.env.VIS_PREVIEW_CHECK === '1';
try {
  for (const engine of test ? [chromium, webkit] : [chromium]) await run(engine, test);
} finally { lines.close(); process.stdin.destroy(); }
