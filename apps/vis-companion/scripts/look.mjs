#!/usr/bin/env node
// Screenshot real components on the real stylesheet: `npm run look -- BackgroundTasks`.
// Options: --theme a,b (default blockether-dark,blockether-light), --device phone,desktop,
// --text (also print the words of each shot). LOOK_DEBUG=1 prints each step.
// Writes look/<scene>.<state>.<device>.<theme>.png. Not part of `npm test`.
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
const root = resolve(import.meta.dirname, '..');
const out = resolve(root, 'look');
mkdirSync(out, { recursive: true });

const server = await createServer({ root, logLevel: 'error', server: { host: '127.0.0.1', port: 0, strictPort: false } });
await server.listen();
const step = (text) => process.env.LOOK_DEBUG && console.error(`look: ${text}`);
step(`server ${server.resolvedUrls.local[0]}`);
const base = server.resolvedUrls.local[0];
const browser = await chromium.launch();
step('browser');
try {
  const list = await browser.newPage();
  await list.goto(`${base}look.html`);
  step('list');
  const known = (await list.textContent('pre'))?.replace('Scenes: ', '').split(', ') ?? [];
  await list.close();
  const scenes = positionals.length ? positionals : known;
  for (const scene of scenes) {
    if (!known.includes(scene)) throw new Error(`Unknown scene ${scene}. Scenes: ${known.join(', ')}`);
  }
  const shots = [];
  for (const device of values.device.split(',')) {
    const context = await browser.newContext(DEVICES[device]);
    const page = await context.newPage();
    page.on('pageerror', (error) => console.error(`${device}: ${error.message}`));
    for (const scene of scenes) {
      // The scene names its states; the page answers them after it loads.
      await page.goto(`${base}look.html?scene=${scene}&state=__list`);
      for (const theme of values.theme.split(',')) {
        for (const state of await page.evaluate(() => window.__lookStates ?? [])) {
          await page.goto(`${base}look.html?scene=${scene}&state=${state}&theme=${theme}`);
          step(`${scene} ${state} ${device} ${theme}`);
          await page.waitForSelector(`body[data-look-ready="${state}"]`, { timeout: 10_000 });
          // The words on the page, for a reader that cannot see the picture.
          if (values.text) console.log(`${scene} ${state} ${device} ${theme}:\n${await page.evaluate(() => document.body.innerText)}\n`);
          const file = resolve(out, `${scene}.${state}.${device}.${theme}.png`);
          await page.screenshot({ path: file });
          shots.push(file);
        }
      }
    }
    await context.close();
  }
  for (const file of shots) console.log(file);
} catch (error) {
  console.error(error);
  process.exitCode = 1;
} finally {
  step('closing');
  await browser.close();
  await server.close();
}
