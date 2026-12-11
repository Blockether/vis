import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { readFile } from 'node:fs/promises';
import { parseArgs } from 'node:util';
import { chromium, webkit } from 'playwright';
import { benchmarkGateway, DELTAS, deltaToken, history, LIVE, MACHINE, TITLE, VIEWPORT } from './bench.mjs';
import { installFrameProbe } from './frame-probe.mjs';

const TIME = Date.UTC(2026, 0, 3, 12);
const CAPTURED = JSON.parse(await readFile(new URL('./fixtures/frame-replay.json', import.meta.url), 'utf8'));
const turns = history(true, 256).toSpliced(128, CAPTURED.length, ...CAPTURED)
  .map((turn, i) => ({ ...turn, position: i + 1, created_at: Date.UTC(2026, 0, 1, 0, i) }));
const historyOracle = Object.fromEntries(turns.map((turn) => [turn.turn_id, {
  position: turn.position, request: turn.request,
  prose: turn.iterations.length === 1 ? turn.iterations[0].assistant_prose.replaceAll('**', '') : null,
}]));
const words = ['Review 1:', 'Review 33:', 'Review 65:', 'Captured reply 1, step 1, paragraph 1.', 'Review 193:',
  'Review 256:', 'bench-delta-1000', 'not-in-frame-replay'];
const liveText = Array.from({ length: 2 * DELTAS }, (_, i) => deltaToken(i + 1)).join(' ');
const row = (id) => `[data-turn-id="${id}"]`;
const phases = (page, name, park) => page.evaluate(([name, park]) => window.frameProbe.phase(name, park), [name, park]);
const settle = (page, minQuietMs = 0) => page.evaluate((ms) => window.frameProbe.settle(ms), minQuietMs);
const hash = (text) => createHash('sha256').update(text).digest('hex');

async function jump(page, id) {
  const rail = page.getByRole('button', { name: 'Jump to a message' });
  // Use native click without mouse hover, which opens a different outline preview.
  await rail.evaluate((button) => button.click());
  const option = page.getByRole('dialog', { name: 'Jump to a message' }).locator(`[data-outline-id="${id}"]`);
  await option.evaluate((button) => button.click());
  // Measure where the actual single click lands; do not retry an app jump.
  await settle(page, 300);
  return page.evaluate((id) => {
    const item = document.querySelector(`[data-turn-id="${id}"]`);
    const port = item?.closest('[aria-label="Transcript"]');
    if (!port) return false;
    const itemBox = item.getBoundingClientRect();
    const viewport = port.getBoundingClientRect();
    return itemBox.top < viewport.bottom && itemBox.bottom > viewport.top;
  }, id);
}

async function atTail(page) {
  await page.waitForFunction(() => {
    const node = document.querySelector('[aria-label="Transcript"]');
    return Math.abs(node.scrollHeight - node.clientHeight - node.scrollTop) <= 1;
  });
}

async function wheel(scroller, distance) {
  const { x, y, width, height } = await scroller.boundingBox();
  const page = scroller.page();
  await page.mouse.move(x + width / 2, y + height / 2);
  await page.mouse.wheel(0, distance);
}

async function fling(scroller) {
  const before = await scroller.evaluate((node) => node.scrollTop);
  await wheel(scroller, -750);
  await scroller.page().waitForFunction((before) =>
    document.querySelector('[aria-label="Transcript"]').scrollTop < before - 100, before);
  await settle(scroller.page());
  await scroller.evaluate(async (node) => {
    // Deterministic deceleration spanning several chunks, with one input per frame.
    for (const step of [8500, 5500, 3600, 2200, 1400, 800, 450, 225, 125, 75]) {
      await new Promise(requestAnimationFrame);
      node.scrollBy({ top: -step, behavior: 'instant' });
    }
  });
  assert(before - await scroller.evaluate((node) => node.scrollTop) > 5000, 'Fling did not cross history');
}

async function findCounts(scroller) {
  return scroller.evaluate((node, words) => {
    if (typeof window.find !== 'function') return null;
    const selection = window.getSelection();
    return Object.fromEntries(words.map((word) => {
      const start = document.createRange();
      start.setStartBefore(node);
      start.collapse(true);
      selection.removeAllRanges();
      selection.addRange(start);
      let count = 0;
      let attempts = 0;
      // No wrap: count forward from the transcript for each word independently.
      while (window.find(word, true, false, false)) {
        if (node.contains(selection.anchorNode)) count++;
        if (++attempts > 10) throw new Error(`Unexpected repeated Find match: ${word}`);
      }
      selection.removeAllRanges();
      return [word, count];
    }));
  }, words);
}

function badFind(counts) {
  return counts && Object.entries(counts).some(([word, count]) => count !== Number(word !== words.at(-1)));
}

async function scenario(browser, directory) {
  const began = performance.now();
  // Preload the transcript for frame parity. This does not test a cold outline fetch.
  const { gateway } = await benchmarkGateway(directory, { turns, preloaded: true, time: TIME });
  const origin = await gateway.start();
  const errors = [];
  const checkpoints = {};
  try {
    const context = await browser.newContext({ viewport: VIEWPORT, serviceWorkers: 'block',
      locale: 'en-GB', timezoneId: 'UTC', colorScheme: 'dark', reducedMotion: 'reduce', deviceScaleFactor: 1 });
    try {
      await context.route('**/*', (route) => new URL(route.request().url()).origin === origin ? route.continue() : route.abort());
      await context.addInitScript(({ origin, machine, time }) => {
        if (location.origin !== origin || window !== window.top) return;
        // Fix the calendar while keeping the app's Date.now-based quiet timers running.
        const BrowserDate = Date;
        const now = () => time + Math.floor(performance.now());
        window.Date = new Proxy(BrowserDate, {
          construct: (target, args, newTarget) => Reflect.construct(target, args.length ? args : [now()], newTarget),
          apply: () => new BrowserDate(now()).toString(),
          get: (target, key) => key === 'now' ? now : Reflect.get(target, key),
        });
        for (const prefix of ['', 'CapacitorStorage.']) {
          localStorage.setItem(`${prefix}vis.connections`, JSON.stringify([{ url: origin, token: 'bench', id: machine, label: 'Frame gate' }]));
          localStorage.setItem(`${prefix}vis.activeConnection`, origin);
          localStorage.setItem(`${prefix}vis.primaryConnection`, origin);
        }
      }, { origin, machine: MACHINE, time: TIME });
      const page = await context.newPage();
      page.setDefaultTimeout(15_000);
      const action = (name) => { if (process.env.FRAME_DEBUG) console.error(name); };
      page.on('pageerror', (error) => errors.push(error.message));
      page.on('console', (message) => {
        if (message.type() === 'error') errors.push(`${message.text()} (${message.location().url})`);
      });
      page.on('response', (response) => {
        if (response.status() >= 400) errors.push(`${response.status()} ${response.url().replace(origin, '')}`);
      });
      await page.goto(origin);
      await page.getByText(TITLE, { exact: true }).click();
      const scroller = page.locator('[role="region"][aria-label="Transcript"]');
      const tail = turns.at(-1).turn_id;
      const oldest = turns[0].turn_id;
      const longTurn = CAPTURED[0].turn_id;
      await scroller.locator(row(tail)).waitFor();
      await atTail(page);
      await scroller.evaluate(installFrameProbe, { liveId: LIVE, liveText, history: historyOracle });
      const actionDefects = {};
      const jumpTo = async (label, id) => {
        if (await jump(page, id)) return true;
        actionDefects[label] = { id, reason: 'single outline jump did not reveal its target' };
        return false;
      };
      const recoverOldest = async () => {
        // The failed jump is already recorded. Start disclosure checks at the
        // intended row even when the app did not deliver the reader there.
        await phases(page, 'manual recovery');
        await scroller.evaluate((node) => node.scrollTo({ top: 0, behavior: 'instant' }));
        await scroller.locator(row(oldest)).waitFor();
        await settle(page);
      };
      const capture = async (name, minQuietMs = 0) => {
        action(name);
        await settle(page, minQuietMs);
        checkpoints[name] = await page.evaluate(() => window.frameProbe.capture());
        assert(checkpoints[name].rows.length, `${name}: no visible rows`);
      };
      await capture('open at bottom', 260);

      await phases(page, 'jump to replay');
      await jumpTo('jump to replay', longTurn);
      await capture('captured replay');
      await phases(page, 'jump to oldest');
      const atOldest = await jumpTo('jump to oldest', oldest);
      await capture('oldest');
      if (!atOldest) await recoverOldest();
      const expand = scroller.locator(row(oldest)).getByRole('button', { name: /^Expand steps/ });
      await phases(page, 'expand');
      await expand.click();
      const collapse = scroller.locator(row(oldest)).getByRole('button', { name: /^Collapse steps/ });
      await collapse.waitFor();
      await capture('expanded disclosure');
      await phases(page, 'jump back');
      await jumpTo('jump back', tail);
      await atTail(page);
      await capture('back at bottom');
      await phases(page, 'fling');
      await fling(scroller);
      await settle(page);
      await phases(page, 'return to disclosure');
      if (!await jumpTo('return to disclosure', oldest)) await recoverOldest();
      await collapse.waitFor();
      await capture('disclosure persisted');
      await phases(page, 'jump back');
      await jumpTo('jump back', tail);
      await atTail(page);

      // A jump deliberately stops following. Give the tail a reader scroll to
      // re-enter follow mode before feeding the stream.
      await wheel(scroller, -180);
      await page.waitForFunction(() => {
        const el = document.querySelector('[aria-label="Transcript"]');
        return el.scrollHeight - el.clientHeight - el.scrollTop > 100;
      });
      await settle(page);
      await wheel(scroller, 360);
      await atTail(page);
      await settle(page);
      action('begin stream');
      assert(gateway.attached, 'Session not attached');
      // Keep the live phase clock at 0s while real elapsed time drives animation
      // frames and the application's observer quiet periods.
      const step = gateway.startReplay({ countdown: 60 * 60 * 1000 });
      const live = scroller.locator(row(LIVE));
      const reply = live.locator('[data-transcript-message]').nth(1).locator('p');
      const stream = async (start) => {
        for (let i = start; i < start + DELTAS; i += 25) {
          step(25);
          await page.waitForFunction(([id, token]) => document
            .querySelector(`[data-turn-id="${id}"]`)?.textContent.includes(token), [LIVE, deltaToken(i + 25)]);
          await page.evaluate(() => new Promise((ok) => requestAnimationFrame(() => requestAnimationFrame(ok))));
        }
      };
      await phases(page, 'following stream');
      await stream(0);
      await atTail(page);
      await capture('first 500 deltas');
      await phases(page, 'wheel up');
      const base = await scroller.evaluate((el) => ({ top: el.scrollTop, distance: -el.clientHeight * 3 }));
      await wheel(scroller, base.distance);
      await page.waitForFunction(({ top, distance }) => {
        const el = document.querySelector('[aria-label="Transcript"]');
        return el.scrollTop < top + distance / 2;
      }, base);
      await capture('three screens above');
      await phases(page, 'parked stream', true);
      await stream(DELTAS);
      await capture('parked after stream');
      assert.equal((await reply.textContent()).trim(), liveText, 'Live reply lost or reordered deltas');

      await phases(page, 'resize narrow');
      // Resize without also flipping orientation: that is a different app transaction.
      await page.setViewportSize({ width: 960, height: VIEWPORT.height });
      await capture('narrow', 260);
      await phases(page, 'resize wide');
      await page.setViewportSize(VIEWPORT);
      await capture('wide', 260);
      const guard = await page.evaluate(() => window.frameProbe.stop());
      Object.assign(guard.defects, actionDefects);
      assert(guard.liveFrames >= 8, 'Too few frames with the running turn in view');
      for (const phase of ['fling', 'following stream', 'parked stream']) {
        assert((guard.counts[phase] ?? 0) >= 8, `${phase}: too few frames sampled`);
      }

      action('AX and Find');
      // ariaSnapshot describes roles/names/states across both Playwright engines.
      const ax = await scroller.ariaSnapshot();
      checkpoints.accessibility = { hash: hash(ax), tree: ax.split('\n') };
      checkpoints.find = await findCounts(scroller);
      assert.deepEqual(errors, [], 'Browser errors');
      assert.deepEqual([...gateway.unknown], [], 'Unmocked routes');
      return { checkpoints, guard, ms: Math.round(performance.now() - began) };
    } finally {
      await context.close();
    }
  } finally {
    await gateway.close();
  }
}

function firstDifference(a, b, path = '') {
  if (Object.is(a, b)) return;
  if (!a || !b || typeof a !== 'object' || typeof b !== 'object') return { path, a, b };
  if (Array.isArray(a) !== Array.isArray(b)) return { path, a, b };
  for (const key of new Set([...Object.keys(a), ...Object.keys(b)])) {
    const difference = firstDifference(a[key], b[key], path ? `${path}.${key}` : key);
    if (difference) return difference;
  }
}

function compare(a, b) {
  return Object.keys(a).flatMap((checkpoint) => {
    const before = a[checkpoint];
    const after = b[checkpoint];
    const diff = firstDifference(before?.tree ?? before, after?.tree ?? after);
    if (!diff) return [];
    return [{ checkpoint, ...diff,
      ...(checkpoint === 'accessibility' ? { aHash: before.hash, bHash: after.hash,
        aLines: before.tree.length, bLines: after.tree.length } : {}),
      ...(checkpoint === 'find' ? { counts: { a: before, b: after } } : {}) }];
  });
}

const { values, positionals } = parseArgs({ allowPositionals: true, options: {
  dir: { type: 'string', default: 'dist-web' }, compare: { type: 'boolean' },
  engine: { type: 'string' }, repeat: { type: 'string', default: '1' },
} });
assert.equal(positionals.length, values.compare ? 2 : 0, 'Usage: frame-suite.mjs [--dir dist-web | --compare <dirA> <dirB>]');
const repeats = Number(values.repeat);
assert(Number.isSafeInteger(repeats) && repeats > 0);
const engines = { chromium, webkit };
assert(!values.engine || Object.hasOwn(engines, values.engine), '--engine must be chromium or webkit');
for (const [engine, launcher] of Object.entries(engines)) {
  if (values.engine && values.engine !== engine) continue;
  const browser = await launcher.launch();
  try {
    for (let run = 1; run <= repeats; run++) {
      try {
        const a = await scenario(browser, values.compare ? positionals[0] : values.dir);
        const b = values.compare ? await scenario(browser, positionals[1]) : null;
        const differences = b ? compare(a.checkpoints, b.checkpoints) : [];
        const result = (entry) => ({ ms: entry.ms, ...entry.guard, find: entry.checkpoints.find,
          ax: entry.checkpoints.accessibility.hash });
        console.log(JSON.stringify({ engine, run, checkpoints: Object.keys(a.checkpoints).length,
          a: result(a), ...(b ? { b: result(b), differences } : {}) }));
        if (differences.length || Object.keys(a.guard.defects).length || (b && Object.keys(b.guard.defects).length) ||
            badFind(a.checkpoints.find) || badFind(b?.checkpoints.find)) {
          process.exitCode = 1;
        }
      } catch (error) {
        console.error(`${engine} run ${run}:`, error);
        process.exitCode = 1;
      }
    }
  } finally {
    await browser.close();
  }
}
