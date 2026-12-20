#!/usr/bin/env node
// Screenshot real components on the real stylesheet: `npm run look -- BackgroundTasks`.
// Options: --theme a,b (default blockether-dark,blockether-light), --device phone,desktop,
// --text (also print the words of each shot). LOOK_DEBUG=1 prints each step.
// Writes look/<scene>.<state>.<device>.<theme>.png. Not part of `npm test`.
// Fast path: each device and theme runs in its own browser context at the same time, a scene loads
// once per device, and its states switch in place through `window.__lookShow`.
import { mkdirSync } from 'node:fs';
import { resolve } from 'node:path';
import { parseArgs } from 'node:util';
import { chromium } from 'playwright';
import { createServer } from 'vite';

const DEVICES = {
  // An iPhone: touch, no fine pointer, so `mouse:` styles stay off as on the phone.
  phone: { viewport: { width: 390, height: 844 }, deviceScaleFactor: 3, isMobile: true, hasTouch: true },
  // Newer iPhones in points: the Pro (402x874) and the Pro Max (440x956).
  'iphone-pro': { viewport: { width: 402, height: 874 }, deviceScaleFactor: 3, isMobile: true, hasTouch: true },
  'iphone-max': { viewport: { width: 440, height: 956 }, deviceScaleFactor: 3, isMobile: true, hasTouch: true },
  desktop: { viewport: { width: 1280, height: 800 }, deviceScaleFactor: 2 },
};

const { values, positionals } = parseArgs({
  allowPositionals: true,
  options: { theme: { type: 'string', default: 'blockether-dark,blockether-light' }, device: { type: 'string', default: 'phone,desktop' }, text: { type: 'boolean', default: false } },
});
const devices = values.device.split(',');
for (const device of devices) if (!DEVICES[device]) throw new Error(`Unknown device ${device}. Devices: ${Object.keys(DEVICES).join(', ')}`);
const themes = values.theme.split(',');
const root = resolve(import.meta.dirname, '..');
const out = resolve(process.env.LOOK_OUT || resolve(root, 'look'));
mkdirSync(out, { recursive: true });

// vite.config.ts reads this: warm up look.html, not the app, and skip the React Compiler.
process.env.VIS_LOOK = '1';
// On a machine busy with other builds the first page can take well over Playwright's 30 s.
const TIMEOUT_MS = Number(process.env.LOOK_TIMEOUT_MS) || 120_000;
const started = Date.now();
const step = (text) => process.env.LOOK_DEBUG && console.error(`look: ${((Date.now() - started) / 1000).toFixed(1)}s ${text}`);
// The server and the browser start together: neither needs the other until the first page.
const [server, browser] = await Promise.all([
  createServer({ root, logLevel: 'error', server: { host: '127.0.0.1', port: 0, strictPort: false } }).then(async (server) => {
    await server.listen();
    return server;
  }),
  chromium.launch(),
]);
const base = server.resolvedUrls.local[0];
step(`server ${base}, browser`);
try {
  const list = await browser.newPage();
  list.setDefaultTimeout(TIMEOUT_MS);
  await list.goto(`${base}look.html`);
  const known = await list.evaluate(() => window.__lookScenes ?? []);
  await list.close();
  step('list');
  const available = new Set(known);
  const scenes = positionals.length ? positionals : known;
  for (const scene of scenes) {
    if (!available.has(scene)) throw new Error(`Unknown scene ${scene}. Scenes: ${known.join(', ')}`);
  }
  const shoot = async ([device, theme]) => {
    const context = await browser.newContext(DEVICES[device]);
    const page = await context.newPage();
    page.setDefaultTimeout(TIMEOUT_MS);
    page.on('pageerror', (error) => console.error(`${device}: ${error.message}`));
    const shots = [];
    for (const scene of scenes) {
      // One load per scene: its module graph compiles once, then states switch in place.
      await page.goto(`${base}look.html?scene=${scene}&state=__list`);
      await page.waitForFunction(() => typeof window.__lookShow === 'function');
      const states = await page.evaluate(() => window.__lookStates ?? []);
      {
        for (const state of states) {
          await page.evaluate(async ([state, theme]) => {
            delete document.body.dataset.lookReady;
            await window.__lookShow(state, theme);
          }, [state, theme]);
          await page.waitForSelector(`body[data-look-ready="${state}"]`);
          step(`${scene} ${state} ${device} ${theme}`);
          // The words on the page, for a reader that cannot see the picture.
          const text = values.text ? await page.evaluate(() => document.body.innerText) : null;
          const file = resolve(out, `${scene}.${state}.${device}.${theme}.png`);
          await page.screenshot({ path: file });
          shots.push({ file, text: text && `${scene} ${state} ${device} ${theme}:\n${text}\n` });
        }
      }
    }
    await context.close();
    return shots;
  };
  // Each device and theme gets its own context, and all of them run at once.
  const shots = (await Promise.all(devices.flatMap((device) => themes.map((theme) => shoot([device, theme]))))).flat();
  for (const { text } of shots) if (text) console.log(text);
  for (const { file } of shots) console.log(file);
  step(`${shots.length} shots`);
} catch (error) {
  console.error(error);
  process.exitCode = 1;
} finally {
  step('closing');
  await Promise.all([browser.close(), server.close()]);
}
