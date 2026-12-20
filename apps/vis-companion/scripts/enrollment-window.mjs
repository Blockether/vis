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
const bundle = await build({
  root, configFile: false, publicDir: false, envFile: false, logLevel: 'silent',
  resolve: { alias: { '@': root + 'src' } }, plugins: [tailwind()],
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
#preview {height:100%; overflow:auto; background:var(--bg); color:var(--fg)}
.sandbox {max-width:60rem; margin:auto; padding:clamp(1rem,4vw,3rem); display:grid; gap:1.25rem}
.sandbox header,.actions {display:flex; flex-wrap:wrap; gap:.75rem; align-items:center}
.sandbox header {position:sticky; top:0; z-index:1; background:var(--bg); padding-block:.6rem; border-bottom:1px solid; justify-content:space-between}
.sandbox h1 {font-size:clamp(1.25rem,3vw,1.8rem); line-height:1.2}
.panels {display:grid; grid-template-columns:repeat(auto-fit,minmax(min(100%,21rem),1fr)); gap:1rem}
.panels article {border:1px solid var(--code-border); padding:1rem; display:flex; flex-direction:column; gap:1rem; align-items:flex-start; min-width:0; scroll-margin-top:5rem}
.panels h2 {font-weight:600}
.panels canvas {max-width:100%; height:auto}
.panels dl {max-width:100%}
.panels dt {text-transform:capitalize}
.panels dd {font: .8rem/1.35 monospace; overflow-wrap:anywhere; margin-bottom:.6rem}
</style><div id="preview"></div><script type="module" src="/${script}"></script></html>`;

async function check(page) {
  const click = name => page.getByRole('button', { name, exact: true }).click();
  let previous;
  const rejectPrevious = () => assert.rejects(
    page.evaluate(approve => window.exchange({ approve }), previous), /Expired or invalid request/);
  for (const [width, choice] of [[320, 'Close'], [320, 'Replay'], [320, 'Decline'], [960, 'Approve']]) {
    await page.setViewportSize({ width, height: 760 });
    await click('New invitation');
    await click('Scan invitation');
    assert.ok(await page.getByRole('button', { name: 'Join' }).isDisabled());
    await page.getByRole('checkbox').click();
    await click('Join');
    await click('Scan response');
    await page.getByText('Studio · Member · Interactive browser').waitFor();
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
  await click('New invitation');
  await click('Scan invitation');
  await click('Not now');
  await click('New invitation');
  await page.getByText('Invitation expired', { exact: true }).first().waitFor({ timeout: 70000 });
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
    let queue = Promise.resolve();
    await page.exposeBinding('exchange', async ({ frame }, action) => {
      if (frame !== page.mainFrame() || frame.url() !== origin) throw new Error('Invalid channel');
      // A cancellation waits for any in-flight proof before clearing its result.
      const reply = queue.then(async () => {
        process.stdout.write(JSON.stringify(action) + '\n');
        const result = JSON.parse((await replies.next()).value);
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
      await check(page);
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
