// Streamed content enters without a jump. Run against a Companion web build:
//   node scripts/check-live-motion.mjs [build] [chromium] [webkit]
// It replays one turn with prose, a digest, more prose and an answer. In each frame it
// reads how far a line on screen moved and how many letters appeared.
import assert from 'node:assert/strict';
import { setTimeout as sleep } from 'node:timers/promises';
import { chromium, webkit } from 'playwright';
import { benchmarkGateway, history, LIVE, MACHINE, TITLE } from './bench.mjs';

const [build = 'dist-web', ...names] = process.argv.slice(2);
const engines = new Set(names);
/** A line may move this far in one frame: a fast scroll, not a jump of a few lines. */
const LARGEST_MOVE_PX = 16;
/** The replay streams about 1 400 letters a second, some 25 in each frame. */
const MOST_LETTERS = 90;
const PROSE = 'The reader sees each word appear in its final place while the view follows the end. ';

/** Runs in the page: one sample per frame, after layout and the resize observers. */
function installProbe(liveId) {
  const box = document.querySelector('[aria-label="Transcript"]');
  const hiddenLetters = () => {
    let count = 0;
    for (const range of CSS.highlights?.get('reveal-hidden') ?? []) {
      // Labels of a digest change in place; only prose counts.
      const { commonAncestorContainer: node } = range;
      const element = node instanceof Element ? node : node.parentElement;
      if (element.closest('[data-search-text]') || element.querySelector('[data-search-text]')) count += range.toString().length;
    }
    return count;
  };
  const prose = () => [...box.querySelectorAll('[data-search-text]')]
    .reduce((sum, element) => sum + element.textContent.length, 0);
  const samples = [];
  let tracked;
  let isRunning = true;
  const channel = new MessageChannel();
  channel.port1.onmessage = () => {
    const live = box.querySelector(`[data-turn-id="${liveId}"]`);
    const top = tracked?.isConnected ? tracked.getBoundingClientRect().top : null;
    samples.push({
      at: performance.now(), top, shown: prose() - hiddenLetters(),
      gap: box.scrollHeight - box.clientHeight - box.scrollTop,
      parts: [...(live?.querySelectorAll('[data-digest-row]') ?? [])].map((el) => Number(getComputedStyle(el).opacity)),
    });
    // The user message of the turn is a fixed line: everything new lands below it.
    tracked ??= live?.firstElementChild ?? undefined;
  };
  const frame = () => {
    channel.port2.postMessage(null);
    if (isRunning) requestAnimationFrame(frame);
  };
  requestAnimationFrame(frame);
  window.liveMotion = () => {
    isRunning = false;
    return samples;
  };
}

async function sample(engine, browser, reducedMotion) {
  const { gateway } = await benchmarkGateway(build, { turns: history(false, 30), preloaded: true });
  const [origin, context] = await Promise.all([
    gateway.start(),
    browser.newContext({ viewport: { width: 420, height: 800 }, serviceWorkers: 'block', reducedMotion }),
  ]);
  try {
    await context.route('**/*', (route) => new URL(route.request().url()).origin === origin ? route.continue() : route.abort());
    await context.addInitScript(({ origin, machine }) => {
      for (const prefix of ['', 'CapacitorStorage.']) {
        localStorage.setItem(`${prefix}vis.connections`, JSON.stringify([{ url: origin, token: 'bench', id: machine, label: 'Motion check' }]));
        localStorage.setItem(`${prefix}vis.activeConnection`, origin);
        localStorage.setItem(`${prefix}vis.primaryConnection`, origin);
      }
    }, { origin, machine: MACHINE });
    const page = await context.newPage();
    page.setDefaultTimeout(10_000);
    const errors = [];
    page.on('pageerror', (error) => errors.push(error.message));
    await page.goto(origin);
    await page.getByText(TITLE, { exact: true }).click();
    await page.getByRole('region', { name: 'Transcript' }).locator('[data-turn-id]').last().waitFor();
    for (let i = 0; !gateway.attached && i < 100; i++) await sleep(30);
    await sleep(800);
    const replay = gateway.startReplay();
    await page.locator(`[data-turn-id="${LIVE}"]`).waitFor();
    await sleep(700);
    await page.evaluate(installProbe, LIVE);
    const write = async (field, flushes) => {
      for (let i = 0; i < flushes; i++) {
        replay.write(field, i % 9 === 8 ? `${PROSE}\n\n` : PROSE);
        await sleep(60);
      }
    };
    await write('assistant_prose', 20);
    replay.block('print("a")', 'a');
    await sleep(500);
    replay.open();
    await write('thinking', 6);
    await write('assistant_prose', 20);
    replay.block('print("b")', 'b');
    await sleep(500);
    replay.open();
    await write('assistant_prose', 20);
    await sleep(900);
    replay.finish();
    await page.locator(`[data-turn-id="${LIVE}"]:not([data-live])`).waitFor();
    await sleep(600);
    const samples = await page.evaluate(() => window.liveMotion());
    const left = await page.evaluate(() => ({
      highlights: [...(CSS.highlights?.keys() ?? [])].filter((name) => name.startsWith('reveal')),
      waiting: document.querySelectorAll('[data-reveal-wait]').length,
    }));
    assert.deepEqual(errors, [], `${engine}: page errors`);
    return { ...summary(samples), left };
  } finally {
    await context.close();
    await gateway.close();
  }
}

function summary(samples) {
  let move = 0;
  let back = 0;
  let letters = 0;
  for (let i = 1; i < samples.length; i++) {
    const [a, b] = [samples[i - 1], samples[i]];
    letters = Math.max(letters, b.shown - a.shown);
    if (a.top === null || b.top === null) continue;
    move = Math.max(move, a.top - b.top);
    back = Math.max(back, b.top - a.top);
  }
  const opacities = samples.flatMap(({ parts }) => parts);
  return {
    frames: samples.length, move, back, letters, gap: samples.at(-1).gap,
    digestFades: opacities.filter((value) => value > 0 && value < 1).length,
    longest: Math.max(...samples.slice(1).map(({ at }, i) => at - samples[i].at)),
  };
}

await Promise.all(Object.entries({ chromium, webkit }).filter(([name]) => !engines.size || engines.has(name))
  .map(async ([engine, launcher]) => {
    const browser = await launcher.launch();
    try {
      const [still, moving] = await Promise.all([sample(engine, browser, 'reduce'), sample(engine, browser, 'no-preference')]);
      console.log(engine, JSON.stringify({ still, moving }, null, 1));
      assert(moving.letters <= MOST_LETTERS, `${engine}: ${moving.letters} letters appeared in one frame`);
      assert(moving.move <= LARGEST_MOVE_PX, `${engine}: a line jumped ${moving.move}px in one frame`);
      assert(moving.back <= 1, `${engine}: a line moved back ${moving.back}px`);
      assert(Math.abs(moving.gap) <= 1, `${engine}: the view lost the end`);
      assert(moving.digestFades > 0, `${engine}: a digest appeared without a fade`);
      assert.deepEqual(moving.left, { highlights: [], waiting: 0 }, `${engine}: the reveal left something behind`);
      console.log(`${engine}: live content enters without a jump`);
    } finally {
      await browser.close();
    }
  }));
