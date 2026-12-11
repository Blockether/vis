import assert from 'node:assert/strict';
import { mkdir, readFile, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { setTimeout as sleep } from 'node:timers/promises';
import { chromium, devices, webkit } from 'playwright';
import { loadFixture } from './bench.mjs';

const viewport = { width: 402, height: 830 };
const phone = { ...devices['iPhone 13'], viewport, isMobile: false, deviceScaleFactor: 1, locale: 'en-GB', colorScheme: 'dark' };
const reader = '[role="region"][aria-label="Transcript"]';
const out = process.env.RASTER_OUT ?? 'raster-out';
const runs = Number(process.env.RASTER_RUNS ?? 3);
assert(Number.isSafeInteger(runs) && runs > 0, 'RASTER_RUNS must be a positive integer');
const variants = {
  baseline: '',
  shadows: '* { box-shadow: none !important }',
  radii: '* { border-radius: 0 !important }',
  clips: '[class*="overflow-clip"] { overflow: visible !important }',
  gradients: '* { background-image: none !important; mask-image: none !important }',
  filters: '* { filter: none !important; backdrop-filter: none !important }',
  opacity: '* { opacity: 1 !important }',
  sticky: '.raster-sticky { position: relative !important }',
  transforms: '* { transform: none !important; translate: none !important; rotate: none !important; scale: none !important }',
  'will-change': '* { will-change: auto !important }',
  'contain-chunks': '[data-turn-chunk] { contain: paint !important }',
  svg: 'svg { visibility: hidden !important }',
  'font-features': '* { font-feature-settings: normal !important }',
  fonts: '* { font-family: monospace !important; font-feature-settings: normal !important }',
  legibility: '* { text-rendering: auto !important }',
  justify: '* { hyphens: none !important; text-align: start !important; text-align-last: start !important }',
  'no-skip': '[style*="content-visibility"] { content-visibility: visible !important }',
  has: '',
  'in-data': '',
};

async function openApp(page, fixture, origin, all) {
  await page.addInitScript(({ origin, machine, all }) => {
    if (location.origin !== origin || window !== window.top) return;
    Object.defineProperty(navigator, 'serviceWorker', { value: undefined });
    for (const prefix of ['', 'CapacitorStorage.']) {
      localStorage.setItem(`${prefix}vis.connections`, JSON.stringify([{ url: origin, token: 'bench', id: machine, label: 'Benchmark gateway' }]));
      localStorage.setItem(`${prefix}vis.activeConnection`, origin);
      localStorage.setItem(`${prefix}vis.primaryConnection`, origin);
    }
    if (!all) return;
    const Native = IntersectionObserver;
    window.IntersectionObserver = class extends Native {
      constructor(callback, options) {
        super((entries, observer) => callback(options?.rootMargin === '200%'
          ? entries.map(({ target }) => ({ target, isIntersecting: true })) : entries, observer), options);
      }
    };
  }, { origin, machine: fixture.machine, all });
  await page.goto(`${origin}/#/s/${fixture.id}?gw=${fixture.machine}`, { waitUntil: 'domcontentloaded' });
  const scroller = page.locator(reader);
  await scroller.getByText(fixture.gateway.turns.at(-1).request, { exact: true }).first().waitFor();
  const oldest = fixture.gateway.turns[0].turn_id;
  for (let attempt = 0; attempt < 3 && !await scroller.locator(`[data-turn-id="${oldest}"]`).count(); attempt++) {
    await page.getByRole('button', { name: 'Jump to a message' }).evaluate((button) => button.click());
    await page.getByRole('dialog', { name: 'Jump to a message' }).locator(`[data-outline-id="${oldest}"]`)
      .evaluate((button) => button.click());
    await sleep(1200);
  }
  await scroller.locator(`[data-turn-id="${oldest}"]`).waitFor();
  await scroller.evaluate(async (box) => {
    let last = box.scrollTop;
    let stable = 0;
    for (let frame = 0; frame < 180 && stable < 6; frame++) {
      await new Promise(requestAnimationFrame);
      const top = box.scrollTop;
      stable = Math.abs(last - top) < .5 ? stable + 1 : 0;
      last = top;
    }
  });
  return scroller;
}

async function removeSelectors(page, needle) {
  return page.evaluate((needle) => {
    let removed = 0;
    function walk(parent) {
      for (let index = parent.cssRules.length - 1; index >= 0; index--) {
        const rule = parent.cssRules[index];
        if (rule.selectorText?.includes(needle)) {
          parent.deleteRule(index);
          removed++;
        } else if (rule.cssRules) walk(rule);
      }
    }
    for (const sheet of document.styleSheets) walk(sheet);
    return removed;
  }, needle);
}

async function captureFixture(page, fixture, origin) {
  const scroller = await openApp(page, fixture, origin, true);
  await page.waitForFunction(({ reader, count }) => document.querySelectorAll(`${reader} [data-turn-id]`).length === count,
    { reader, count: fixture.gateway.turns.length });
  await page.evaluate(() => document.fonts.ready);
  // Read computed positions only on elements whose generated classes can make them sticky.
  return scroller.evaluate((box) => {
    for (const el of box.querySelectorAll('[class*="sticky"]')) {
      if (getComputedStyle(el).position === 'sticky') el.classList.add('raster-sticky');
    }
    const clone = document.documentElement.cloneNode(true);
    clone.querySelectorAll('script, link[rel="modulepreload"]').forEach((el) => el.remove());
    return `<!doctype html>${clone.outerHTML}`;
  });
}

async function inspectFrames(page, frames, box) {
  return page.evaluate(async ({ frames, box, viewport }) => {
    const canvas = document.createElement('canvas');
    canvas.width = 120;
    canvas.height = 160;
    const ctx = canvas.getContext('2d', { willReadFrequently: true });
    const band = [];
    for (const [index, frame] of frames.entries()) {
      const image = new Image();
      image.src = `data:image/jpeg;base64,${frame}`;
      await image.decode();
      const x = image.width / viewport.width;
      const y = image.height / viewport.height;
      ctx.drawImage(image, (box.x + box.width * .08) * x, (box.y + box.height * .15) * y,
        box.width * .84 * x, box.height * .65 * y, 0, 0, 120, 160);
      const rgba = ctx.getImageData(0, 0, 120, 160).data;
      let flat = 0;
      for (let row = 0; row < 160; row++) {
        let lo = 255, hi = 0;
        for (let col = 0; col < 120; col++) {
          const i = (row * 120 + col) * 4;
          const luma = (rgba[i] * 2 + rgba[i + 1] * 5 + rgba[i + 2]) / 8;
          lo = Math.min(lo, luma);
          hi = Math.max(hi, luma);
        }
        flat = hi - lo < 12 ? flat + 1 : 0;
        if (flat >= 112) { band.push(index); break; }
      }
    }
    return band;
  }, { frames, box, viewport });
}

// Playwright has no public WebKit Inspector session. This uses the pinned in-process
// transport only for an explicitly requested diagnostic run.
async function startInspector(page) {
  if (!process.env.RASTER_TIMELINE) return async () => ({});
  const session = page._connection.toImpl(page).delegate._session;
  const layers = async () => {
    const { root } = await session.send('DOM.getDocument');
    const { layers } = await session.send('LayerTree.layersForNode', { nodeId: root.nodeId });
    return { count: layers.length, bytes: layers.reduce((sum, { memory }) => sum + memory, 0),
      paints: layers.reduce((sum, { paintCount }) => sum + paintCount, 0) };
  };
  const records = [];
  const collect = ({ record }) => records.push(record);
  await session.send('LayerTree.enable');
  const before = await layers();
  session.on('Timeline.eventRecorded', collect);
  await session.send('Timeline.enable');
  await session.send('Timeline.start', { maxCallStackDepth: 0 });
  return async () => {
    await session.send('Timeline.stop');
    session.off('Timeline.eventRecorded', collect);
    await session.send('Timeline.disable');
    const after = await layers();
    await session.send('LayerTree.disable');
    const ms = {};
    function sum(record) {
      const { type, startTime, endTime, children } = record;
      if (['RecalculateStyles', 'Layout', 'Paint', 'Composite'].includes(type)
        && Number.isFinite(startTime) && Number.isFinite(endTime)) {
        ms[type] = (ms[type] ?? 0) + (endTime - startTime) * 1000;
      }
      children?.forEach(sum);
    }
    records.forEach(sum);
    return { timelineRecords: records.length, ms, layers: { before, after } };
  };
}

async function fling(page, scroller, name) {
  const box = await scroller.boundingBox();
  assert(box && box.height > 300, 'Transcript viewport missing');
  await scroller.evaluate((el) => { el.scrollTop = el.scrollHeight - el.clientHeight - 2000; });
  await sleep(650);
  await page.screenshot({ path: join(out, `${name}.png`) });
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  const start = await scroller.evaluate((el) => el.scrollTop);
  const frames = [];
  await page.screencast.start({ size: viewport, fps: 60, quality: 75,
    onFrame: ({ data }) => { frames.push(data.toString('base64')); } });
  await sleep(200);
  const first = frames.length;
  const stopInspector = await startInspector(page);
  let diagnostics;
  try {
    for (let step = 0; step < 16; step++) {
      await page.mouse.wheel(0, -3500);
      await sleep(60);
    }
    await sleep(250);
  } finally {
    diagnostics = await stopInspector();
    await page.screencast.stop();
  }
  const end = await scroller.evaluate((el) => el.scrollTop);
  const band = await inspectFrames(page, frames, box);
  if (band.length) await writeFile(join(out, `${name}-band.jpg`), Buffer.from(frames[band.at(-1)], 'base64'));
  const travel = Math.round(start - end);
  return { valid: frames.length - first >= 8 && travel >= 25_000,
    frames: frames.length - first, band: band.filter((index) => index >= first).length,
    initialBand: band.filter((index) => index < first).length, initialFrames: first, travel, ...diagnostics };
}

async function main() {
  await mkdir(out, { recursive: true });
  const fixture = await loadFixture();
  const origin = await fixture.gateway.start();
  let browser;
  let snapshotBrowser;
  try {
    browser = await webkit.launch({ headless: !process.env.RASTER_HEADED });
    const useChromium = process.env.RASTER_CAPTURE_CHROMIUM
      && !process.env.RASTER_LIVE && !process.env.RASTER_LIVE_ONLY;
    if (useChromium) snapshotBrowser = await chromium.launch();
    const context = await (snapshotBrowser ?? browser).newContext(phone);
    const page = await context.newPage();
    page.setDefaultTimeout(45_000);
    page.on('pageerror', (error) => console.error(error));
    if (process.env.BENCH_DEBUG) {
      page.on('console', (message) => console.error(message.type(), message.text()));
      page.on('requestfailed', (request) => console.error(request.url(), request.failure()));
    }
    if (process.env.RASTER_LIVE || process.env.RASTER_LIVE_ONLY) {
      for (let run = 0; run < runs; run++) {
        const sample = await fling(page, await openApp(page, fixture, origin, false), `live-${run}`);
        console.log(JSON.stringify({ run, name: 'live', ...sample }));
      }
      if (process.env.RASTER_LIVE_ONLY) return;
    }
    const staticPath = join(out, 'transcript.html');
    const html = process.env.RASTER_REUSE ? await readFile(staticPath, 'utf8') : await captureFixture(page, fixture, origin);
    await writeFile(staticPath, html);
    await context.close();
    const staticContext = await browser.newContext(phone);
    const staticPage = await staticContext.newPage();
    await staticPage.route('**/raster-static.html', (route) => route.fulfill({ contentType: 'text/html', body: html }));
    const selected = (process.env.RASTER_VARIANTS ?? Object.keys(variants).join(',')).split(',');
    for (let run = 0; run < runs; run++) {
      for (const name of [...selected.slice(run % selected.length), ...selected.slice(0, run % selected.length)]) {
        assert(Object.hasOwn(variants, name), `Unknown variant ${name}`);
        await staticPage.goto(`${origin}/raster-static.html`);
        if (variants[name]) await staticPage.addStyleTag({ content: variants[name] });
        const removedRules = name === 'has' ? await removeSelectors(staticPage, ':has(')
          : name === 'in-data' ? await removeSelectors(staticPage, 'in-data-') : undefined;
        await staticPage.evaluate(() => document.fonts.ready);
        const sample = await fling(staticPage, staticPage.locator(reader), `${name}-${run}`);
        console.log(JSON.stringify({ run, name, removedRules, ...sample }));
      }
    }
  } finally {
    await snapshotBrowser?.close();
    await browser?.close();
    await fixture.gateway.close();
  }
}

await main();
