// Run against a Companion web build with Playwright's Chromium and WebKit installed.
import assert from 'node:assert/strict';
import { setTimeout as sleep } from 'node:timers/promises';
import { chromium, webkit } from 'playwright';
import { benchmarkGateway, deltaToken, history, LIVE, MACHINE, TITLE } from './bench.mjs';

const [build = 'dist-web', ...names] = process.argv.slice(2);
const engines = new Set(names);
for (const [engine, launcher] of Object.entries({ chromium, webkit })) {
  if (engines.size && !engines.has(engine)) continue;
  const browser = await launcher.launch();
  try {
    for (const parked of [true, false]) {
      const turns = history(false, 40);
      const { gateway } = await benchmarkGateway(build, { turns, preloaded: true });
      const origin = await gateway.start();
      const context = await browser.newContext({ viewport: { width: 420, height: 800 }, serviceWorkers: 'block' });
      try {
        await context.route('**/*', (route) => new URL(route.request().url()).origin === origin ? route.continue() : route.abort());
        await context.addInitScript(({ origin, machine }) => {
          if (location.origin !== origin || window !== window.top) return;
          for (const prefix of ['', 'CapacitorStorage.']) {
            localStorage.setItem(`${prefix}vis.connections`, JSON.stringify([{ url: origin, token: 'bench', id: machine, label: 'Scroll check' }]));
            localStorage.setItem(`${prefix}vis.activeConnection`, origin);
            localStorage.setItem(`${prefix}vis.primaryConnection`, origin);
          }
        }, { origin, machine: MACHINE });
        const page = await context.newPage();
        page.setDefaultTimeout(10_000);
        await page.goto(origin);
        await page.getByText(TITLE, { exact: true }).click();
        const port = page.getByRole('region', { name: 'Transcript' });
        await port.locator(`[data-turn-id="${turns.at(-1).turn_id}"]`).waitFor();
        for (let i = 0; !gateway.attached && i < 100; i++) await sleep(30);
        const replay = gateway.startReplay({ separator: (n) => n % 20 ? ' ' : '\n\n' });
        const turn = port.locator(`[data-turn-id="${LIVE}"]`);
        for (let i = 0; i < 20; i++) {
          replay(25);
          await sleep(35);
        }
        await turn.getByText(deltaToken(500), { exact: false }).waitFor({ state: 'attached' });
        await page.waitForFunction(() => {
          const box = document.querySelector('[aria-label="Transcript"]');
          return box.scrollHeight - box.clientHeight - box.scrollTop < 1;
        });
        await sleep(500);
        if (parked) {
          const { x, y, width, height } = await port.boundingBox();
          await page.mouse.move(x + width / 2, y + height / 2);
          await page.mouse.wheel(0, -100);
          await page.waitForFunction(() => {
            const box = document.querySelector('[aria-label="Transcript"]');
            return box.scrollHeight - box.clientHeight - box.scrollTop >= 90;
          });
          await sleep(750);
        }
        await port.evaluate((box, turnId) => {
          const measure = (token) => {
            const turn = box.querySelector(`[data-turn-id="${turnId}"]`);
            if (!turn) return null;
            const fold = box.getBoundingClientRect().top;
            const walker = document.createTreeWalker(turn, NodeFilter.SHOW_TEXT);
            const range = document.createRange();
            // Justified lines and streaming spans can split a marker between nodes.
            // Find it in the whole reply and track its first glyph across reflows.
            let node = walker.nextNode();
            let offset = 0;
            for (const match of turn.textContent.matchAll(/bench-delta-\d+/g)) {
              if (token && token !== match[0]) continue;
              while (node && offset + node.length <= match.index) {
                offset += node.length;
                node = walker.nextNode();
              }
              if (!node) return null;
              range.setStart(node, match.index - offset);
              range.setEnd(node, match.index - offset + 1);
              const y = range.getBoundingClientRect().top - fold;
              if (token || (y >= 64 && y < box.clientHeight - 24)) return { token: match[0], y };
            }
            return null;
          };
          const anchor = measure();
          if (!anchor) throw Error('No visible reply line');
          let worst = 0;
          let frame;
          let last;
          const frames = [];
          const channel = new MessageChannel();
          // Sample after layout and the app's ResizeObserver corrections.
          channel.port1.onmessage = () => {
            const next = measure(anchor.token);
            worst = Math.max(worst, next ? Math.abs(next.y - anchor.y) : Infinity);
            const state = [next?.y, box.scrollTop, box.scrollHeight, box.querySelector('[data-live]')?.querySelector('[aria-busy]')?.getAttribute('aria-busy')];
            const key = state.join();
            if (key !== last) {
              last = key;
              frames.push(state);
            }
          };
          const schedule = () => {
            channel.port2.postMessage(null);
            frame = requestAnimationFrame(schedule);
          };
          frame = requestAnimationFrame(schedule);
          window.turnScrollProbe = {
            stop: () => {
              cancelAnimationFrame(frame);
              channel.port1.close();
              channel.port2.close();
            },
            read: () => ({ worst, frames, viewport: box.clientHeight, y: measure(anchor.token)?.y,
              gap: box.scrollHeight - box.clientHeight - box.scrollTop }),
          };
        }, LIVE);
        if (parked) {
          replay(20);
          await turn.getByText(deltaToken(520), { exact: false }).waitFor({ state: 'attached' });
        }
        replay.finish();
        await port.locator(`[data-turn-id="${LIVE}"]:not([data-live])`).waitFor();
        await sleep(400);
        const settled = await page.evaluate(() => window.turnScrollProbe.read());
        // The saved footer has a slightly smaller line height than the live status.
        assert(settled.worst <= (parked ? 1 : 3), `${engine} (${parked ? 'reading' : 'following'}): reply moved ${settled.worst}px on completion: ${JSON.stringify(settled.frames)}`);
        if (!parked) assert(Math.abs(settled.gap) <= 1, `${engine}: completion lost follow mode`);
        replay.suggest();
        await page.getByRole('button', { name: 'Try another example' }).waitFor();
        await sleep(200);
        const suggested = await page.evaluate(() => {
          window.turnScrollProbe.stop();
          return window.turnScrollProbe.read();
        });
        assert.equal(suggested.viewport, settled.viewport, `${engine}: suggestion resized the transcript`);
        assert(Math.abs(suggested.y - settled.y) <= 1, `${engine}: suggestion moved the reply`);
      } finally {
        await context.close();
        await gateway.close();
      }
    }
    console.log(`${engine}: turn scroll stable`);
  } finally {
    await browser.close();
  }
}
