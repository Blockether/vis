// Find in a long session: Cmd/Ctrl+F and a search hit land on the exact text,
// centred, even when its turn is far away and unmounted, and stay put afterwards.
import assert from 'node:assert/strict';
import { parseArgs } from 'node:util';
import { chromium, webkit } from 'playwright';
import { benchmarkGateway, DELTAS, deltaToken, history, LIVE, MACHINE, TITLE, VIEWPORT } from './bench.mjs';

const COUNT = 2000;
const NEEDLE = deltaToken(10);
const SEEDS = new Map([[2, 'request'], [999, 'reply'], [1989, 'request']]);
const turns = history(false, COUNT).map((turn, index) => {
  const side = SEEDS.get(index);
  if (side === 'request') return { ...turn, request: `${turn.request} Compare ${NEEDLE} here.` };
  if (side !== 'reply') return turn;
  const [step] = turn.iterations;
  return { ...turn, iterations: [{ ...step, assistant_prose: `${step.assistant_prose} Then ${NEEDLE} again.` }] };
});
const GLOBAL = 'Review 7:';

// Fixture oracle, independent of the client: stored turns only, in transcript order.
function searchHits(query) {
  const folded = query.toLowerCase();
  if (!folded.trim()) return [];
  return turns.flatMap((turn, turn_position) => [
    ['request', turn.request], ...turn.iterations.map((step) => ['reply', step.assistant_prose]),
  ].flatMap(([side, text]) => {
    const snippet = text.replaceAll('**', '');
    const start = snippet.toLowerCase().indexOf(folded);
    return start < 0 ? [] : [{ turn_id: turn.turn_id, turn_position, side, snippet,
      offsets: [{ start, end: start + query.length }] }];
  }));
}

function transcriptSearch(params) {
  const hits = searchHits(params.get('q') ?? '');
  const offset = Number(params.get('offset') ?? 0);
  const page = hits.slice(offset, offset + Number(params.get('limit') ?? 50));
  const next = offset + page.length;
  return { hits: page, total: hits.length, next_offset: next < hits.length ? next : null };
}

function sessionSearch(params, row) {
  const hits = searchHits(params.get('q') ?? '').slice(0, 5).map((hit) => ({ ...hit, at: null }));
  const sessions = hits.length ? [{ ...row, match: { rank: 1, is_in_reply: true, hits } }] : [];
  return { sessions, total: sessions.length, has_more: false, next_cursor: null };
}

const shortcut = process.platform === 'darwin' ? 'Meta+f' : 'Control+f';

/**
 * Where the painted hit is, against the transcript viewport. A task can see a commit before
 * the frame's ResizeObserver corrects the scroller; read what the frame painted, as the
 * frame probe does: after the refresh's layout and observers.
 */
const hitState = (page) => page.evaluate(async () => {
  await new Promise((done) => requestAnimationFrame(() => {
    const channel = new MessageChannel();
    channel.port1.onmessage = done;
    channel.port2.postMessage(0);
  }));
  const port = document.querySelector('[role="region"][aria-label="Transcript"]');
  const box = port.getBoundingClientRect();
  const ranges = [...(CSS.highlights?.get('transcript-hit') ?? [])];
  const rect = ranges[0]?.getBoundingClientRect();
  const max = port.scrollHeight - port.clientHeight;
  return {
    count: ranges.length,
    text: ranges[0]?.toString() ?? null,
    texts: ranges.map((range) => `${range.toString()}@${range.startContainer.parentElement?.closest('p,div')?.textContent?.slice(0, 60)}`),
    turn: ranges[0]?.startContainer.parentElement?.closest('[data-turn-id]')?.dataset.turnId ?? null,
    onScreen: !!rect && rect.height > 0 && rect.top >= box.top && rect.bottom <= box.bottom,
    centre: rect ? Math.round(rect.top + rect.height / 2 - (box.top + box.height / 2)) : null,
    clamped: port.scrollTop <= 0 || port.scrollTop >= max - 1,
    top: Math.round(port.scrollTop),
  };
});

/** Every painted frame for `ms`: the scroll offset and the hit's line must not move. */
const drift = (page, ms) => page.evaluate(async (ms) => {
  const port = document.querySelector('[role="region"][aria-label="Transcript"]');
  const samples = [];
  const end = performance.now() + ms;
  // A posted message runs after this refresh's layout and ResizeObserver work.
  const painted = () => new Promise((done) => requestAnimationFrame(() => {
    const channel = new MessageChannel();
    channel.port1.onmessage = done;
    channel.port2.postMessage(0);
  }));
  while (performance.now() < end) {
    await painted();
    const [range] = [...(CSS.highlights?.get('transcript-hit') ?? [])];
    const rows = port.querySelectorAll('[data-turn-id]');
    samples.push([port.scrollTop, range ? range.getBoundingClientRect().top : NaN, port.scrollHeight, rows.length,
      rows[0]?.dataset.turnId.slice(-4), document.querySelector('[aria-busy=true]') ? 1 : 0]);
  }
  const spread = (i) => Math.max(...samples.map((s) => s[i])) - Math.min(...samples.map((s) => s[i]));
  const path = samples.filter((s, i) => i === 0 || s[0] !== samples[i - 1][0] || s[1] !== samples[i - 1][1])
    .map(([top, line, ...rest]) => [Math.round(top), Math.round(line), ...rest]);
  return { frames: samples.length, scroll: spread(0), line: spread(1), path };
}, ms);

async function expectLanding(page, label, turnId, status) {
  const bar = page.getByRole('search', { name: 'Transcript search' });
  await page.waitForFunction(({ status, turnId }) => {
    const bar = document.querySelector('[aria-label="Transcript search"]');
    return bar?.querySelector('output')?.textContent?.trim() === status &&
      bar.dataset.findTurnId === turnId && bar.dataset.findVisible === 'true';
  }, { status, turnId });
  assert(await bar.isVisible());
  const state = await hitState(page);
  const still = await drift(page, 600);
  const ok = state.count >= 1 && state.turn === turnId && state.text?.toLowerCase() === NEEDLE.toLowerCase() &&
    state.onScreen && (Math.abs(state.centre) <= 2 || state.clamped) && still.scroll === 0 && still.line === 0;
  assert(ok, `${label}: ${JSON.stringify({ turnId, state, still })}`);
  return { ...state, ...still };
}

async function scenario(browser, directory) {
  const { gateway } = await benchmarkGateway(directory, { turns, transcriptSearch, sessionSearch });
  const origin = await gateway.start();
  const errors = [];
  const result = {};
  let stage = 'open';
  try {
    const context = await browser.newContext({ viewport: VIEWPORT, serviceWorkers: 'block',
      locale: 'en-GB', timezoneId: 'UTC', reducedMotion: 'reduce', deviceScaleFactor: 1 });
    try {
      await context.route('**/*', (route) => new URL(route.request().url()).origin === origin ? route.continue() : route.abort());
      await context.addInitScript(({ origin, machine }) => {
        if (location.origin !== origin || window !== window.top) return;
        for (const prefix of ['', 'CapacitorStorage.']) {
          localStorage.setItem(`${prefix}vis.connections`, JSON.stringify([{ url: origin, token: 'bench', id: machine, label: 'Find gate' }]));
          localStorage.setItem(`${prefix}vis.activeConnection`, origin);
          localStorage.setItem(`${prefix}vis.primaryConnection`, origin);
        }
      }, { origin, machine: MACHINE });
      const page = await context.newPage();
      page.setDefaultTimeout(20_000);
      page.on('pageerror', (error) => errors.push(error.message));
      page.on('response', (response) => {
        // The search dialog's project filter is not part of this fixture.
        if (response.url().includes('/v1/projects?')) return;
        if (response.status() >= 400) errors.push(`${response.status()} ${response.url().replace(origin, '')}`);
      });
      await page.goto(origin);
      await page.getByText(TITLE, { exact: true }).click();
      const scroller = page.locator('[role="region"][aria-label="Transcript"]');
      await scroller.locator(`[data-turn-id="${turns.at(-1).turn_id}"]`).waitFor();
      stage = 'stream';
      const step = gateway.startReplay();
      step(DELTAS);
      await page.waitForFunction(([id, token]) => document.querySelector(`[data-turn-id="${id}"]`)?.textContent.includes(token),
        [LIVE, deltaToken(DELTAS)]);
      assert.equal(await scroller.locator(`[data-turn-id="${turns[2].turn_id}"]`).count(), 0, 'Far turn is already mounted');

      const composer = page.getByLabel('Message Vis');
      await composer.focus();
      await page.keyboard.press(shortcut);
      const input = page.getByRole('searchbox', { name: 'Find in transcript' });
      await input.waitFor();
      assert(await input.evaluate((node) => node === document.activeElement), 'Find did not take focus');
      await input.fill(NEEDLE);
      const order = [turns[2].turn_id, turns[999].turn_id, turns[1989].turn_id, LIVE];
      stage = 'first landing';
      result.first = await expectLanding(page, 'first', order[0], '1 of 4');
      const next = page.getByRole('button', { name: 'Next match' });
      const previous = page.getByRole('button', { name: 'Previous match' });
      for (const i of [1, 2, 3, 0]) {
        await next.click();
        result[`next ${i + 1}`] = await expectLanding(page, `next ${i + 1}`, order[i], `${i + 1} of 4`);
      }
      for (const i of [3, 2, 1]) {
        await previous.click();
        result[`previous ${i + 1}`] = await expectLanding(page, `previous ${i + 1}`, order[i], `${i + 1} of 4`);
      }
      await input.fill('zz-not-in-session');
      await page.getByText('No matches').waitFor();
      assert.equal((await hitState(page)).count, 0, 'A new query kept the old highlight');
      await input.fill(NEEDLE);
      await expectLanding(page, 'again', order[0], '1 of 4');
      const before = (await hitState(page)).top;
      await page.keyboard.press('Escape');
      await input.waitFor({ state: 'detached' });
      const closed = await hitState(page);
      assert(await composer.evaluate((node) => node === document.activeElement), 'Escape did not restore focus');
      assert.equal(closed.count, 0, 'Escape kept the highlight');
      assert.equal(closed.top, before, 'Escape moved the transcript');

      stage = 'open at point';
      // Open at point: a message hit of the session search opens the session at that text.
      await page.goto(origin);
      await page.getByRole('button', { name: 'Search sessions' }).first().click();
      await page.getByLabel('Search session titles and messages').fill(GLOBAL);
      await page.getByRole('button', { name: new RegExp(GLOBAL) }).first().click();
      const target = turns[6].turn_id;
      await page.waitForFunction((id) => [...(CSS.highlights?.get('transcript-hit') ?? [])]
        .some((range) => range.startContainer.parentElement?.closest('[data-turn-id]')?.dataset.turnId === id), target);
      const landed = await hitState(page);
      const still = await drift(page, 600);
      assert(landed.turn === target && landed.text?.toLowerCase() === 'review' && landed.onScreen &&
        (Math.abs(landed.centre) <= 2 || landed.clamped) && still.scroll === 0 && still.line === 0,
      `open at point: ${JSON.stringify({ landed, still })}`);
      result['open at point'] = { ...landed, ...still };
      assert.deepEqual(errors, [], 'Browser errors');
      return result;
    } catch (error) {
      const state = await context.pages()[0]?.evaluate(() => document.querySelector('[aria-label="Transcript search"]')?.textContent).catch(() => null);
      throw new Error(`${stage}: ${error.message}\n${state}`);
    } finally {
      await context.close();
    }
  } finally {
    await gateway.close();
  }
}

const { values } = parseArgs({ options: {
  dir: { type: 'string', default: 'dist-web' }, engine: { type: 'string' }, repeat: { type: 'string', default: '1' },
} });
const engines = { chromium, webkit };
for (const [engine, launcher] of Object.entries(engines)) {
  if (values.engine && values.engine !== engine) continue;
  const browser = await launcher.launch();
  try {
    for (let run = 1; run <= Number(values.repeat); run++) {
      try {
        console.log(JSON.stringify({ engine, run, ok: true, result: await scenario(browser, values.dir) }));
      } catch (error) {
        console.log(JSON.stringify({ engine, run, ok: false, error: String(error.message ?? error) }));
        process.exitCode = 1;
      }
    }
  } finally {
    await browser.close();
  }
}
