// Run from apps/vis-companion after npm ci, playwright install chromium and npm run build:web.
// Compare builds on the same host, without other benchmarks or builds running.
// Use --check-history or --check-first-press in a separate parity run, not for timings.
// Compare with the control report using --history-baseline <json> --check-history --runs 1.
// Use --transcript-dom <json> to save raw markup; --transcript-dom-baseline compares it.
// --transcript-dom-warm-all pins paint-skip to its warm state for a stable markup comparison.
// Capture idle and history heap snapshots with --heap-snapshot <path prefix> --runs 1.
// Pass --scroll-probe --runs 1 to check compositor frames instead of timing a stream.
// --scroll-report counts bad frames without failing; add --headed for Mac GPU raster.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { createWriteStream } from 'node:fs';
import { readFile, readdir, writeFile } from 'node:fs/promises';
import { createServer } from 'node:http';
import { arch, cpus, platform, release } from 'node:os';
import { extname, join, relative, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import { finished } from 'node:stream/promises';
import { setTimeout as sleep } from 'node:timers/promises';
import { parseArgs } from 'node:util';
import { gunzipSync, gzipSync } from 'node:zlib';
import { chromium } from 'playwright';
import { censusHistoryFibers } from './bench-fibers.mjs';
import { checkFirstHistoryPress, checkHistory, compareHistory, transcriptDOM, watchHistoryAnchor } from './bench-history.mjs';
import { probeFastScroll } from './bench-scroll.mjs';

// BENCH_OBSERVERS=1 counts registrations by target, outside comparison runs.

const SESSION = '5adc5b34-3731-47af-8284-f8e1de11c426';
const LIVE = 'ea83d1a8-3014-4957-aad7-835a74b48170';
const MACHINE = '09bb6493-ec5c-4a81-ac16-fba7aad27ec5';
const EPOCH = 'bench-epoch';
const TITLE = 'Companion benchmark session';
const TURNS = Number(process.env.BENCH_TURNS ?? 2_000);
const DELTAS = 500;
const DELTA_MS = 10;
const IDLE_MS = 10_000;
const WAIT_MS = 120_000;
const TS = Date.UTC(2026, 0, 1);
const API = `/v1/sessions/${SESSION}`;
const VIEWPORT = { width: 1440, height: 900 };
const MIME = {
  '.css': 'text/css', '.html': 'text/html', '.js': 'text/javascript',
  '.json': 'application/json', '.mjs': 'text/javascript', '.png': 'image/png',
  '.svg': 'image/svg+xml', '.wasm': 'application/wasm', '.woff': 'font/woff',
  '.woff2': 'font/woff2', '.webp': 'image/webp', '.ico': 'image/x-icon',
};

const isScript = (path) => /\.m?js$/.test(path);
const contractJson = (path) => readFile(new URL(`../../../contract/${path}`, import.meta.url), 'utf8').then(JSON.parse);

async function readBuild(directory) {
  const files = new Map();
  for (const entry of await readdir(directory, { recursive: true, withFileTypes: true })) {
    if (!entry.isFile()) continue;
    const path = join(entry.parentPath, entry.name);
    const name = `/${relative(directory, path).split('\\').join('/')}`;
    files.set(name, { path, mime: MIME[extname(name)] ?? 'application/octet-stream' });
    if (isScript(name)) {
      const raw = await readFile(path);
      Object.assign(files.get(name), { bytes: raw.length, gzip: gzipSync(raw).length });
    }
  }
  assert(files.has('/index.html'), `${directory} has no index.html; build Companion first`);
  return files;
}

function scriptSizes(files, paths) {
  const sizes = { raw_bytes: 0, gzip_bytes: 0 };
  for (const path of new Set(paths)) {
    const file = files.get(path);
    if (file?.bytes === undefined) continue;
    sizes.raw_bytes += file.bytes;
    sizes.gzip_bytes += file.gzip;
  }
  return sizes;
}

function history(richHistory, count = TURNS) {
  return Array.from({ length: count }, (_, index) => {
    const position = index + 1;
    const turn_id = `17000000-0000-4000-8000-${String(position).padStart(12, '0')}`;
    return {
      turn_id, position, created_at: TS + index * 6_000, status: 'completed',
      request: `Benchmark history request ${position}. Check the example and report the result.`,
      iterations: [{
        position: 1,
        assistant_prose: `Review ${position}: **all checks passed**. The report lists the result and the next step.`,
        forms: richHistory && [0, Math.floor(TURNS / 2), TURNS - 1].includes(index)
          ? [{ source: `print(${position})`, duration_ms: 12 }] : [],
      }],
    };
  });
}

/** A turn as the gateway sends it: whole steps and their revisions (docs/TRANSCRIPT.md). */
function wireTurn({ iterations = [], ...turn }) {
  const steps = iterations.map(({ forms = [], id: _, ...step }, index) => {
    const position = step.position ?? index + 1;
    const id = `${turn.turn_id}:${position}`;
    return {
      revision: 1, status: 'done', ...step, id, position,
      blocks: forms.map(({ source, code, ...form }, at) => ({
        status: 'done', ...form, id: `${id}:${at}`, index: at, code: code ?? source,
      })),
    };
  });
  return { ...turn, steps, revisions: steps.map(({ id, position, revision, status }) => ({ id, position, revision, status })) };
}

function transcriptPage(turns, search) {
  const limit = Number(search.get('limit') ?? 24);
  const offset = Number(search.get('offset') ?? Math.max(0, turns.length - limit));
  // Respect the client's window; do not make a short tail read paint all 2,000 rows.
  return { turns: turns.slice(offset, offset + limit).map(wireTurn), offset, total: turns.length, has_more: offset > 0 };
}

function makeGateway(protocol, answers, frameTemplates, files, { turns, title, preloaded, time, transcriptSearch }) {
  const capabilityFixture = answers['GET /v1/capabilities'];
  const clock = time === undefined ? Date.now : () => time;
  const root = '/bench/companion';
  const row = {
    id: SESSION, title, root, status: 'idle', live: false,
    channel: 'web', agent_name: 'Vis', goal: null, model: null, created_at: TS,
    project_id: null, project_name: null, project_position: null, group_id: null,
    favorite_rank: null, archived_at: null, origin: null, is_awaiting_input: false,
    awaiting_input_count: 0, current_turn_id: null, was_interrupted: false, was_failed: false,
    team: { active: 0, total: 0 },
    agent: { role: 'leader', session_id: SESSION, leader_id: SESSION, interactive: true },
    turn_count: turns.length, answer_count: turns.length, server_time_ms: TS,
    modified_at: new Date(turns.at(-1).created_at).toISOString(),
  };
  const counts = { session_count: 1, live_count: 0, awaiting_count: 0, unread_count: 0, stopped_count: 0 };
  const project = { root, project_id: null, name: '', last_activity_ms: turns.at(-1).created_at, ...counts };
  const streams = new Map();
  const sockets = new Set();
  const unknown = new Set();
  let nextStream = 0;
  let firstPageReads = 0;
  let forkPosts = 0;
  let target;
  let completed;
  let liveSteps = [];
  const headOf = ({ id, position, revision, status }) => ({ id, position, revision, status });
  let origin;
  const send = (stream, event) => stream.write(`data: ${JSON.stringify(event)}\n\n`);
  const server = createServer((request, response) => {
    serve(request, response).catch((error) => {
      console.error(`Mock gateway ${request.method} ${request.url}:`, error);
      if (!response.headersSent) response.writeHead(500);
      response.end();
    });
  });
  server.on('connection', (socket) => {
    sockets.add(socket);
    socket.on('close', () => sockets.delete(socket));
  });

  async function serve(req, res) {
    const url = new URL(req.url, origin);
    const path = decodeURIComponent(url.pathname);
    if (process.env.BENCH_DEBUG) console.error(req.method, url.pathname, url.search);
    const json = (body, status = 200) => {
      res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' });
      res.end(JSON.stringify(body));
    };
    if (path === '/v1/attach' && req.method === 'GET') {
      const id = `bench-${++nextStream}`;
      streams.set(id, res);
      const heartbeat = setInterval(() => res.write(': heartbeat\n\n'), 15_000);
      res.once('close', () => {
        clearInterval(heartbeat);
        streams.delete(id);
        if (target === res) target = undefined;
      });
      res.writeHead(200, { 'Content-Type': 'text/event-stream', 'Cache-Control': 'no-cache' });
      send(res, { type: 'stream.ready', stream_id: id, epoch: EPOCH, server_time_ms: clock(), max_sessions: 32 });
      return;
    }
    if (path.startsWith('/v1/attach/') && req.method === 'POST') {
      const stream = streams.get(path.slice('/v1/attach/'.length));
      if (!stream) return json({ message: 'No such stream' }, 404);
      const chunks = [];
      for await (const chunk of req) chunks.push(chunk);
      const { attach, detach } = JSON.parse(Buffer.concat(chunks).toString());
      const attached = attach.filter(({ session_id }) => session_id === SESSION);
      if (detach.includes(SESSION) && target === stream) target = undefined;
      for (const { attach_id } of attached) {
        target = stream;
        send(stream, { type: 'session.attached', session_id: SESSION,
          attach_id, epoch: EPOCH, seq: 0, reset: true, is_live: false, server_time_ms: clock(), turn: null });
      }
      return json({ attached: attached.map(({ session_id, attach_id }) => ({ session_id, attach_id })),
        detached: detach, missing: [] });
    }
    if (path === '/healthz') return json({ status: 'ok', id: MACHINE, protocol });
    if (path === '/v1/capabilities') return json({
      version: capabilityFixture.version, addresses: [origin], protocol,
      features: {
        ...capabilityFixture.features,
        attachments: { ...capabilityFixture.features.attachments, enabled: false },
        voice: { ...capabilityFixture.features.voice, enabled: false, selected: null, engines: [] },
        speech: { ...capabilityFixture.features.speech, is_enabled: false, selected: null, engines: [] },
      },
    });
    if (path === '/v1/machines/order') return json({ machine_ids: [MACHINE] });
    if (path === '/v1/web/brand') return json({});
    if (path === '/v1/proxy') return json({
      is_enabled: false, port: null, allowed_domains: [], denied_domains: [], ports: [],
    });
    if (path === '/v1/admin/status') return json(answers['GET /v1/admin/status']);
    if (path === '/v1/sessions/actions/search') return json({
      ...answers['GET /v1/sessions/actions/search'], query: url.searchParams.get('q') ?? '',
      sessions: [], total: 0, has_more: false, next_cursor: null,
    });
    if (path === `${API}/suggest`) return json([]);
    if (path === '/v1/router') return json({ providers: [] });
    if (path === '/v1/apps') return json({ views: [] });
    if (path === `${API}/app-launchers`) return json({ apps: [] });
    if (path === '/v1/session-groups') return json({
      project_id: null, groups: [], total: 0, session_total: 0, has_more: false,
      limit: url.searchParams.has('limit') ? Number(url.searchParams.get('limit')) : null,
      offset: Number(url.searchParams.get('offset') ?? 0),
    });
    if (path === '/v1/settings') {
      if (url.searchParams.has('ids') || url.searchParams.has('global_ids')) return json({ items: {} });
      return json({ scope: url.searchParams.get('scope') ?? 'global',
        target_id: url.searchParams.get('target_id'), groups: [], revision: 'bench' });
    }
    if (path === `${API}/read` && req.method === 'PUT') {
      req.resume();
      return json({ session_id: SESSION, reader: 'bench', seen_answers: turns.length, is_unread: false });
    }
    if (path.startsWith(`${API}/turns/`) && path.endsWith('/attachments')) return json({ attachments: [] });
    if (path === '/v1/sessions') {
      const matches = !url.searchParams.has('after') && url.searchParams.get('archived') !== 'only' &&
        (!url.searchParams.has('root') || url.searchParams.get('root') === root);
      return json({ sessions: matches ? [row] : [], total: Number(matches), has_more: false, next_cursor: null,
        awaiting: [], grouped: [], overview: { projects: [project], project_count: 1, ...counts } });
    }
    if (path === API) return json({
      ...row, attach: { epoch: EPOCH, cursor: 0 }, queued_turns: [], queue_paused: null,
      transcript: preloaded ? { turns: turns.map(wireTurn), offset: 0, total: turns.length, has_more: false }
        : transcriptPage(turns, url.searchParams), live_views: { views: [] },
      input_views: { requests: [] }, model_settings: { model: null, default: null },
    });
    if (path === `${API}/transcript/search` && transcriptSearch) {
      return json(transcriptSearch(url.searchParams));
    }
    if (path === `${API}/transcript`) {
      const page = transcriptPage(turns, url.searchParams);
      if (page.offset === 0) firstPageReads++;
      return json(page);
    }
    if (path === `${API}/forks` && req.method === 'POST') {
      forkPosts++;
      return json({ message: 'Fork recorded by benchmark' }, 409);
    }
    if (path === `${API}/forks`) return json({ turns: turns.map(({ iterations, ...point }) => point) });
    if (path === `${API}/turns/${LIVE}` && completed && url.searchParams.has('wait_ms')) {
      await sleep(350);
      return json(completed);
    }
    if (path.startsWith(`${API}/turns/`) && path.endsWith('/steps')) {
      const turn_id = path.split('/').at(-2);
      const turn = turns.find((item) => item.turn_id === turn_id);
      const { steps, revisions } = turn ? wireTurn(turn) : { steps: liveSteps, revisions: liveSteps.map(headOf) };
      return json({ turn_id, steps, revisions });
    }
    if (path === `${API}/turns/${LIVE}` && target) {
      return json({ turn_id: LIVE, status: 'running', request: 'Benchmark live request' });
    }
    if (path.startsWith('/v1/')) {
      unknown.add(`${req.method} ${path.replace(API, '/v1/sessions/:sid')}`);
      return json({ message: 'Route not in benchmark fixture' }, 404);
    }
    const file = files.get(path) ?? files.get(`${path.replace(/\/$/, '')}/index.html`) ??
      (!extname(path) && req.headers.accept?.includes('text/html') ? files.get('/index.html') : undefined);
    if (!file || !['HEAD', 'GET'].includes(req.method)) {
      res.writeHead(404).end();
      return;
    }
    res.writeHead(200, { 'Content-Type': file.mime, 'Cache-Control': 'no-store' });
    res.end(req.method === 'HEAD' ? undefined : await readFile(file.path));
  }

  return {
    turns, unknown,
    get firstPageReads() { return firstPageReads; },
    get forkPosts() { return forkPosts; },
    async start() {
      server.listen(0, '127.0.0.1');
      await once(server, 'listening');
      origin = `http://127.0.0.1:${server.address().port}`;
      return origin;
    },
    async close() {
      const closed = once(server, 'close');
      server.close();
      for (const socket of sockets) socket.destroy();
      await closed;
    },
    get attached() { return Boolean(target); },
    startReplay({ countdown = 0, separator = () => ' ' } = {}) {
      const stream = target;
      assert(stream && !stream.destroyed, 'No active subscription for the benchmark session');
      const [start, opened, delta] = frameTemplates;
      const now = clock();
      let seq = 0;
      let index = 0;
      let current;
      liveSteps = [];
      const emit = (event) => {
        assert(!stream.destroyed && target === stream, 'Client lost the session attach during replay');
        send(stream, { ...event, session_id: SESSION, turn_id: LIVE, ts: clock(), seq: ++seq });
      };
      emit({ ...start, position: turns.at(-1).position + 1, request: 'Benchmark live request', created_at: now, started_at: now + countdown });
      const step = (count) => {
        for (let n = 0; n < count; n++) step.write('assistant_prose', deltaToken(++index) + separator(index));
      };
      /** Open the next step. The step before it is done. */
      step.open = () => {
        const previous = current;
        if (previous) Object.assign(previous, { status: 'done', revision: previous.revision + 1 });
        const position = liveSteps.length + 1;
        current = { id: `${LIVE}:${position}`, position, revision: 1, status: 'running', blocks: [] };
        liveSteps.push(current);
        emit({ ...opened, step: current, ...(previous ? { previous: headOf(previous) } : {}) });
      };
      /** Append streamed text to the open step. */
      step.write = (field, text) => {
        const offset = current[field]?.length ?? 0;
        const base_revision = current.revision++;
        current[field] = (current[field] ?? '') + text;
        emit({ ...delta, step_id: current.id, base_revision, revision: current.revision, field, offset, text });
      };
      /** Add a finished tool call to the open step. */
      step.block = (code, stdout) => {
        const at = current.blocks.length;
        current.revision++;
        current.blocks.push({ id: `${current.id}:${at}`, index: at, status: 'done', code, stdout, started_at: clock(), duration_ms: 20 });
        emit({ ...opened, step: current });
      };
      step.open();
      step.finish = () => {
        Object.assign(current, { status: 'done', revision: current.revision + 1 });
        const content = [{ id: 'final-prose', type: 'prose', markdown: current.assistant_prose }];
        const steps = liveSteps.map(headOf);
        completed = { turn_id: LIVE, status: 'completed', position: turns.length + 1,
          created_at: now, completed_at: clock(), duration_ms: clock() - now,
          request: 'Benchmark live request', content, iteration_count: liveSteps.length,
          steps: liveSteps, revisions: steps };
        emit({ schema: 1, type: 'turn.completed', status: 'completed', position: completed.position, content, steps });
      };
      step.suggest = () => emit({ schema: 1, type: 'session.prompt_suggested', text: 'Try another example' });
      return step;
    },
    async replay() {
      const step = this.startReplay();
      const begin = performance.now();
      for (let index = 1; index <= DELTAS; index++) {
        // Use absolute deadlines so timer drift does not slowly change the workload.
        await sleep(Math.max(0, begin + index * DELTA_MS - performance.now()));
        step(1);
      }
      // Leave the turn live: a terminal frame would show the fetched row instead.
    },
  };
}

function metrics(cdp) {
  return cdp.send('Performance.getMetrics').then(({ metrics }) =>
    Object.fromEntries(metrics.map(({ name, value }) => [name, value])));
}

async function heap(cdp, page) {
  await cdp.send('HeapProfiler.collectGarbage');
  const { usedSize, totalSize } = await cdp.send('Runtime.getHeapUsage');
  return {
    used_bytes: usedSize, total_bytes: totalSize,
    performance_used_bytes: await page.evaluate(() => performance.memory.usedJSHeapSize),
  };
}

// Snapshots include content from the page. Store them locally, not in git.
async function snapshotHeap(cdp, path) {
  const file = createWriteStream(path, { mode: 0o600, flags: 'wx' });
  await once(file, 'open');
  const onChunk = ({ chunk }) => file.write(chunk);
  cdp.on('HeapProfiler.addHeapSnapshotChunk', onChunk);
  const capture = async () => {
    try {
      await cdp.send('HeapProfiler.takeHeapSnapshot', { exposeInternals: true });
      file.end();
    } catch (error) {
      file.destroy();
      throw error;
    } finally {
      cdp.off('HeapProfiler.addHeapSnapshotChunk', onChunk);
    }
  };
  await Promise.all([finished(file), capture()]);
  console.error(`Wrote ${path}`);
}

/** The stored turns the transcript has mounted now. */
function mountedRows(transcript) {
  return transcript.locator('[data-turn-id]').count();
}

/**
 * Scroll from the top of the transcript to its end, a screen per two frames, as a
 * reader who reads the whole session. Reports the work, the long tasks, and the most
 * turns mounted at once: a transcript that keeps all it has shown grows with the session.
 */
async function scrollThrough(page, cdp, transcript) {
  // A wheel, not a script write: the transcript tells the reader's scroll from its own.
  const box = await transcript.boundingBox();
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  const [before, start] = await Promise.all([metrics(cdp), page.evaluate(() => performance.now())]);
  let most = 0;
  let steps = 0;
  for (let stuck = 0; stuck < 10 && steps < 10_000; steps++) {
    await page.mouse.wheel(0, box.height * 0.9);
    const now = await transcript.evaluate(async (scroller) => {
      const frame = () => new Promise((done) => requestAnimationFrame(done));
      await frame();
      await frame();
      return { rows: scroller.querySelectorAll('[data-turn-id]').length,
        rest: scroller.scrollHeight - scroller.clientHeight - scroller.scrollTop };
    });
    most = Math.max(most, now.rows);
    if (now.rest < 4) stuck++;
    else stuck = 0;
  }
  const swept = await page.evaluate((from) => {
    const tasks = window.bench.longTasks().filter(({ startTime }) => startTime >= from);
    return { elapsed_ms: performance.now() - from, long_tasks: tasks.length,
      long_task_ms: tasks.reduce((sum, task) => sum + task.duration, 0) };
  }, start);
  return { ...swept, steps, mounted_rows_max: most, ...workMetrics(before, await metrics(cdp)) };
}

/**
 * Scroll up from the end, half a screen per wheel, as a reader who goes back in a long
 * session. The turn on the middle line must move by the wheel's distance and no more:
 * a chunk that mounts above it at a height other than its placeholder must not move it.
 */
async function scrollUpDrift(page, transcript, steps = 200) {
  const box = await transcript.boundingBox();
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  const distance = Math.round(box.height / 2);
  const drifts = [];
  for (let step = 0; step < steps; step++) {
    const before = await transcript.evaluate((scroller) => {
      const middle = scroller.getBoundingClientRect().top + scroller.clientHeight / 2;
      const rows = [...scroller.querySelectorAll('[data-turn-id]')];
      const row = rows.find((candidate) => candidate.getBoundingClientRect().bottom > middle);
      window.benchDriftRow = row ?? null;
      return { top: row?.getBoundingClientRect().top ?? null, scrollTop: scroller.scrollTop };
    });
    if (before.scrollTop < distance) break;
    await page.mouse.wheel(0, -distance);
    const after = await transcript.evaluate(async (scroller) => {
      const frame = () => new Promise((done) => requestAnimationFrame(done));
      // Wait for the wheel and every correction it sets off to come to rest.
      let last = -1;
      for (let still = 0, frames = 0; still < 3 && frames < 120; frames++) {
        await frame();
        if (Math.abs(scroller.scrollTop - last) < 0.5) still++;
        else still = 0;
        last = scroller.scrollTop;
      }
      const row = window.benchDriftRow;
      return row?.isConnected ? row.getBoundingClientRect().top : null;
    });
    if (before.top !== null && after !== null) drifts.push(Math.abs(after - before.top - distance));
  }
  return {
    steps: drifts.length,
    max_drift_px: Math.max(0, ...drifts),
    drifted_steps: drifts.filter((drift) => drift > 2).length,
  };
}

async function returnToTail(transcript) {
  await transcript.evaluate((element) => { element.scrollTop = element.scrollHeight; });
  await transcript.page().waitForFunction(() => {
    const scroller = document.querySelector('[role="region"][aria-label="Transcript"]');
    return scroller && scroller.scrollHeight - scroller.scrollTop - scroller.clientHeight < 4;
  });
}

function workMetrics(before, after) {
  return {
    script_ms: (after.ScriptDuration - before.ScriptDuration) * 1_000,
    task_ms: (after.TaskDuration - before.TaskDuration) * 1_000,
    layout_ms: (after.LayoutDuration - before.LayoutDuration) * 1_000,
    style_ms: (after.RecalcStyleDuration - before.RecalcStyleDuration) * 1_000,
  };
}

async function measure(browser, gateway, origin, files, { startupOnly, historyIdleMs, snapshotPrefix, checkHistoryParity, checkFirstPress, captureDOM, warmDOM, scrollProbe, scrollReport, skipReadThrough }) {
  const touch = checkFirstPress && process.env.BENCH_FIRST_PRESS_TOUCH === '1';
  const context = await browser.newContext({ viewport: VIEWPORT, serviceWorkers: 'block', hasTouch: touch });
  const errors = [];
  try {
    await context.route('**/*', (route) => new URL(route.request().url()).origin === origin
      ? route.continue() : route.abort()); // Keep the workload local and disable the HTTP cache.
    const page = await context.newPage();
    page.setDefaultTimeout(WAIT_MS);
    page.on('pageerror', (error) => { errors.push(error.message); console.error(error); });
    if (process.env.BENCH_DEBUG) page.on('console', (message) => console.error(`Browser ${message.type()}:`, message.text()));
    if (warmDOM) {
      await page.addInitScript(() => {
        // Scroll can warm different nested boxes between two runs of the same
        // build. Leave page loading and the prose observer native; only the
        // paint-skip observer sees all of its measured boxes as warm.
        const NativeObserver = window.IntersectionObserver;
        window.IntersectionObserver = class extends NativeObserver {
          constructor(callback, options) {
            super(callback, options);
            this.reportWarm = options?.rootMargin === '100%' ? callback : null;
          }
          observe(target) {
            if (this.reportWarm && target.matches('article[aria-busy], section[data-transcript-part]')) {
              const entry = { target, isIntersecting: true };
              if (this.warmEntries) this.warmEntries.push(entry);
              else {
                this.warmEntries = [entry];
                queueMicrotask(() => {
                  const entries = this.warmEntries;
                  this.warmEntries = null;
                  this.reportWarm(entries, this);
                });
              }
              return;
            }
            super.observe(target);
          }
        };
      });
    }
    if (process.env.BENCH_OBSERVERS) {
      await page.addInitScript(() => {
        const nativeObserve = IntersectionObserver.prototype.observe;
        const counts = {};
        const targets = new Map();
        const allTargets = new WeakSet();
        const total = { calls: 0, unique_targets: 0 };
        IntersectionObserver.prototype.observe = function (target) {
          const group = target.matches('[data-earlier-steps]') ? 'earlier_steps'
            : target.matches('[data-transcript-message]') ? 'assistant_turn'
              : target.matches('[data-transcript-part]') ? 'trace_segment'
                : target.closest('[aria-label="Transcript"]') ? 'other_transcript'
                  : 'outside_transcript';
          const count = counts[group] ??= { calls: 0, unique_targets: 0 };
          if (!targets.has(group)) targets.set(group, new WeakSet());
          const seen = targets.get(group);
          count.calls++;
          total.calls++;
          if (!seen.has(target)) {
            seen.add(target);
            count.unique_targets++;
          }
          if (!allTargets.has(target)) {
            allTargets.add(target);
            total.unique_targets++;
          }
          return nativeObserve.call(this, target);
        };
        window.benchObserverCounts = { total, by_group: counts };
      });
    }
    const cdp = await context.newCDPSession(page);
    await cdp.send('Performance.enable');
    await page.addInitScript(({ origin, session, machine, first, last }) => {
      if (location.origin !== origin || window !== window.top) return;
      for (const prefix of ['', 'CapacitorStorage.']) {
        localStorage.setItem(`${prefix}vis.connections`, JSON.stringify([{ url: origin, token: 'bench', id: machine, label: 'Benchmark gateway' }]));
        localStorage.setItem(`${prefix}vis.activeConnection`, origin);
        localStorage.setItem(`${prefix}vis.primaryConnection`, origin);
      }
      const entries = [];
      const observer = new PerformanceObserver((list) => entries.push(...list.getEntries()));
      observer.observe({ type: 'longtask', buffered: true });
      performance.setResourceTimingBufferSize(10_000);
      window.bench = { longTasks: () => [...entries, ...observer.takeRecords()] };
      const markVisible = () => {
        const row = document.querySelector(`[data-session-id="${session}"]`);
        if (row?.checkVisibility() && row.getBoundingClientRect().width > 0) {
          window.bench.sessionsVisible = performance.now();
        } else requestAnimationFrame(markVisible);
      };
      requestAnimationFrame(markVisible);
      const ready = {};
      window.bench.ready = ready;
      const starts = {};
      const watchTurn = (metric, turn) => {
        const watching = metric in starts;
        starts[metric] = performance.now();
        if (watching) return;
        const selector = `[role="region"][aria-label="Transcript"] [data-turn-id="${turn}"]`;
        // Record the DOM commit in the page, before Playwright or the gateway poll sees it.
        const mark = () => {
          if (!document.querySelector(selector)) return;
          ready[metric] = performance.now() - starts[metric];
          changes.disconnect();
        };
        const changes = new MutationObserver(mark);
        changes.observe(document, { childList: true, subtree: true });
        mark();
      };
      document.addEventListener('click', (event) => {
        if (!(event.target instanceof Element)) return;
        if (event.target.closest(`[data-session-id="${session}"]`)) {
          watchTurn('session_tail_ready_ms', last);
        } else if (event.target.closest(`[data-outline-id="${first}"]`)) {
          // Time the jump that mounts the row, not the delay before a retry.
          watchTurn('history_jump_ready_ms', first);
        }
      }, { capture: true });
    }, { origin, session: SESSION, machine: MACHINE,
      first: gateway.turns[0].turn_id, last: gateway.turns.at(-1).turn_id });
    await page.goto(origin, { waitUntil: 'domcontentloaded' });
    await page.waitForFunction(() => window.bench?.sessionsVisible && performance.getEntriesByName('first-contentful-paint').length);
    if (process.env.BENCH_DEBUG) console.error('Sessions visible');
    if (!scrollProbe) await sleep(IDLE_MS);
    const startup = await page.evaluate(() => ({
      first_contentful_paint_ms: performance.getEntriesByName('first-contentful-paint')[0].startTime,
      sessions_visible_ms: window.bench.sessionsVisible,
      paths: performance.getEntriesByType('resource')
        .filter((entry) => entry.startTime <= window.bench.sessionsVisible && new URL(entry.name).origin === location.origin)
        .map((entry) => decodeURIComponent(new URL(entry.name).pathname)),
    }));
    const { paths, ...timing } = startup;
    const initial_js = scriptSizes(files, paths);
    if (startupOnly) {
      assert.deepEqual(errors, [], 'Uncaught browser errors');
      assert.deepEqual([...gateway.unknown], [], 'Unmocked gateway routes');
      return { ...timing, initial_js };
    }
    const idle_heap = await heap(cdp, page);
    if (snapshotPrefix) await snapshotHeap(cdp, `${snapshotPrefix}-idle.heapsnapshot`);

    if (process.env.BENCH_DEBUG) console.error('Opening session');
    await page.getByText(TITLE, { exact: true }).click();
    const transcript = page.getByRole('region', { name: 'Transcript' });
    await transcript.getByText(gateway.turns.at(-1).request, { exact: true }).first().waitFor();
    const outline = page.getByRole('button', { name: 'Jump to a message' });
    const first = gateway.turns[0].turn_id;
    const oldest = transcript.locator(`[data-turn-id="${first}"]`);
    const reads = gateway.firstPageReads;
    // The automatic earlier-page load can be in flight when the outline opens;
    // its jump is ignored then. Retry only when no request for page zero was made.
    for (let attempt = 0; attempt < 3 && gateway.firstPageReads === reads; attempt++) {
      await outline.evaluate((button) => button.click());
      await page.getByRole('dialog', { name: 'Jump to a message' })
        .locator(`[data-outline-id="${first}"]`).evaluate((button) => button.click());
      for (let waited = 0; waited < 2_000 && gateway.firstPageReads === reads; waited += 100) {
        await sleep(100);
      }
      if (gateway.firstPageReads === reads) console.error('Transcript jump did not request page zero');
    }
    assert(gateway.firstPageReads > reads, 'Outline could not load the first page');
    await oldest.waitFor();
    const ready = await page.evaluate(() => window.bench.ready);
    assert(Number.isFinite(ready.session_tail_ready_ms), 'Could not time the tail mount');
    assert(Number.isFinite(ready.history_jump_ready_ms), 'Could not time the oldest turn mount');
    if (process.env.BENCH_DEBUG) console.error('Mounted oldest turn');
    const jump_rows = await mountedRows(transcript);
    // From the oldest turn, read the whole session down to its end.
    const scroll_through = checkHistoryParity || checkFirstPress || captureDOM || skipReadThrough
      ? undefined : await scrollThrough(page, cdp, transcript);
    await returnToTail(transcript);
    const history_rows = await mountedRows(transcript);
    // A transcript may keep fewer turns than the session has, never none.
    assert(history_rows > 0 && history_rows <= TURNS, `Mounted ${history_rows} of ${TURNS} turns`);
    // Let history layout and paint settle outside the timed interval.
    await sleep(1_000);
    if (scrollProbe) {
      const events = [];
      if (scrollReport) {
        cdp.on('Tracing.dataCollected', ({ value }) => events.push(...value));
        const categories = ['cc', 'devtools.timeline'];
        if (TRACE) categories.push('blink', 'v8', 'gpu', 'disabled-by-default-devtools.timeline.invalidationTracking');
        await cdp.send('Tracing.start', {
          transferMode: 'ReportEvents', traceConfig: { includedCategories: categories },
        });
      }
      if (PROFILE) {
        await cdp.send('Profiler.enable');
        await cdp.send('Profiler.setSamplingInterval', { interval: 200 });
        await cdp.send('Profiler.start');
      }
      const before = await metrics(cdp);
      let after;
      const scroll_frames = await probeFastScroll(page, cdp, transcript, VIEWPORT, {
        reportOnly: scrollReport,
        onCaptured: async () => {
          after = await metrics(cdp);
          if (PROFILE) {
            const { profile } = await cdp.send('Profiler.stop');
            await writeFile(PROFILE, JSON.stringify(profile));
            printHotspots(profile);
          }
          if (!scrollReport) return;
          const done = new Promise((resolve) => cdp.once('Tracing.tracingComplete', resolve));
          await cdp.send('Tracing.end');
          await done;
        },
      });
      const main = events.find((event) => event.name === 'thread_name' && event.args?.name === 'CrRendererMain');
      const commits = events.filter((event) => event.ph === 'X' && event.name === 'ProxyMain::BeginMainFrame::commit' &&
        event.pid === main?.pid && event.tid === main?.tid).length;
      if (TRACE) await writeFile(TRACE, JSON.stringify({ traceEvents: events, start: before.Timestamp, end: after.Timestamp }));
      assert.deepEqual(errors, [], 'Uncaught browser errors');
      assert.deepEqual([...gateway.unknown], [], 'Unmocked gateway routes');
      return { history_rows, scroll_frames, scroll: { ...workMetrics(before, after), ...(scrollReport ? { commits } : {}) }, ...ready };
    }
    const history_heap = await heap(cdp, page);
    const scroll_up = scroll_through ? await scrollUpDrift(page, transcript) : undefined;
    if (scroll_up) await returnToTail(transcript);
    const history = { jump_rows, history_rows, ...(scroll_through && { scroll_through, scroll_up }) };
    // Snapshot pauses can run into the session's stream deadline. Stop before replay.
    if (snapshotPrefix) {
      await snapshotHeap(cdp, `${snapshotPrefix}-history.heapsnapshot`);
      assert.deepEqual(errors, [], 'Uncaught browser errors');
      assert.deepEqual([...gateway.unknown], [], 'Unmocked gateway routes');
      return { idle_heap, history_heap, ...history, fiber_census: await censusHistoryFibers(transcript) };
    }

    if (captureDOM) {
      const transcript_dom = await transcriptDOM(page, transcript, gateway.turns, captureDOM);
      assert.deepEqual(errors, [], 'Uncaught browser errors');
      assert.deepEqual([...gateway.unknown], [], 'Unmocked gateway routes');
      return { history_rows, transcript_dom };
    }

    if (checkFirstPress) {
      // Jump back after reaching the tail so the probe tests the actual landing.
      await outline.evaluate((button) => button.click());
      await page.getByRole('dialog', { name: 'Jump to a message' })
        .locator(`[data-outline-id="${first}"]`).evaluate((button) => button.click());
      const first_press = await checkFirstHistoryPress(page, first, () => gateway.forkPosts, { touch });
      assert.deepEqual(errors, [], 'Uncaught browser errors');
      assert.deepEqual([...gateway.unknown], [], 'Unmocked gateway routes');
      return { history_rows, first_press };
    }
    const parity = checkHistoryParity ? await checkHistory(page, cdp, transcript, gateway.turns) : null;

    let historyIdle = {};
    if (historyIdleMs > 0) {
      const before = await metrics(cdp);
      await sleep(historyIdleMs);
      historyIdle = { history_idle: workMetrics(before, await metrics(cdp)) };
    }

    if (process.env.BENCH_OBSERVERS) {
      console.error('IntersectionObserver registrations:', await page.evaluate(() => window.benchObserverCounts));
    }
    if (process.env.BENCH_DEBUG) console.error('Replaying live turn');
    const traceEvents = [];
    if (TRACE) {
      cdp.on('Tracing.dataCollected', ({ value }) => traceEvents.push(...value));
      await cdp.send('Tracing.start', { transferMode: 'ReportEvents',
        traceConfig: { includedCategories: ['devtools.timeline', 'disabled-by-default-devtools.timeline', 'blink', 'v8', 'cc', 'gpu'] } });
    }
    if (PROFILE) {
      await cdp.send('Profiler.enable');
      await cdp.send('Profiler.setSamplingInterval', { interval: 200 });
      await cdp.send('Profiler.start');
    }
    if (parity) await watchHistoryAnchor(transcript);
    const before = await metrics(cdp);
    const started = await page.evaluate(() => performance.now());
    await gateway.replay();
    const live = transcript.locator(`[data-turn-id="${LIVE}"]`);
    const tail = `bench-delta-${String(DELTAS).padStart(3, '0')}`;
    await live.getByText(tail, { exact: false }).last().waitFor();
    const rendered = (await live.textContent()).match(/bench-delta-\d{3}/g) ?? [];
    assert.deepEqual(rendered, Array.from({ length: DELTAS }, (_, index) =>
      `bench-delta-${String(index + 1).padStart(3, '0')}`), 'The browser must render every streamed delta in order');
    const perf = await page.evaluate(async (start) => {
      await new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done)));
      const end = performance.now();
      const tasks = window.bench.longTasks().filter(({ startTime }) => startTime >= start && startTime < end);
      return { elapsed_ms: end - start, long_tasks: tasks.length,
        long_task_ms: tasks.reduce((sum, task) => sum + task.duration, 0),
        longest_task_ms: Math.max(0, ...tasks.map(({ duration }) => duration)) };
    }, started);
    const after = await metrics(cdp);
    if (TRACE) {
      const done = new Promise((resolve) => cdp.once('Tracing.tracingComplete', resolve));
      await cdp.send('Tracing.end');
      await done;
      await writeFile(TRACE, JSON.stringify({ traceEvents }));
      printTraceTotals(traceEvents);
    }
    if (PROFILE) {
      const { profile } = await cdp.send('Profiler.stop');
      await writeFile(PROFILE, JSON.stringify(profile));
      printHotspots(profile);
    }
    const stream_heap = await heap(cdp, page);
    if (parity) Object.assign(parity, await watchHistoryAnchor(transcript, 'stop'));
    assert.deepEqual(errors, [], 'Uncaught browser errors');
    assert.deepEqual([...gateway.unknown], [], 'Unmocked gateway routes');
    return {
      ...timing, initial_js, idle_heap, history_heap, ...historyIdle,
      ...ready, ...history,
      ...(parity && { history_parity: parity }),
      stream: { ...perf, history_rows, deltas: rendered.length,
        ...workMetrics(before, after), heap: stream_heap },
    };
  } finally {
    await context.close();
  }
}

let PROFILE = '';
let TRACE = '';
/** Print the trace events of the renderer main thread with the most self time, by name. */
function printTraceTotals(events) {
  const main = events.find((event) => event.name === 'thread_name' && event.args?.name === 'CrRendererMain');
  const ours = events.filter((event) => event.ph === 'X' && event.dur && main &&
    event.pid === main.pid && event.tid === main.tid).sort((a, b) => a.ts - b.ts || b.dur - a.dur);
  const self = new Map();
  const stack = [];
  for (const event of ours) {
    while (stack.length && stack.at(-1).ts + stack.at(-1).dur <= event.ts) stack.pop();
    const parent = stack.at(-1);
    if (parent) self.set(parent.name, (self.get(parent.name) ?? 0) - event.dur / 1_000);
    self.set(event.name, (self.get(event.name) ?? 0) + event.dur / 1_000);
    stack.push(event);
  }
  const rows = [...self].sort((a, b) => b[1] - a[1]).slice(0, 30)
    .map(([name, ms]) => `${ms.toFixed(0).padStart(7)} ms  ${name}`).join('\n');
  console.error(`Main thread self time by trace event:\n${rows}`);
}
/** Print the functions with the most self time, and with the most total time, in a CPU profile. */
function printHotspots(profile) {
  const byId = new Map(profile.nodes.map((node) => [node.id, node]));
  const parent = new Map();
  for (const node of profile.nodes) for (const child of node.children ?? []) parent.set(child, node.id);
  const self = new Map();
  const total = new Map();
  const deltas = profile.timeDeltas;
  const label = ({ callFrame: f }) => `${f.functionName || '(anonymous)'} ${f.url.split('/').pop()}:${f.lineNumber + 1}`;
  profile.samples.forEach((id, index) => {
    const ms = (deltas[index] ?? 0) / 1_000;
    const leaf = label(byId.get(id));
    self.set(leaf, (self.get(leaf) ?? 0) + ms);
    const seen = new Set();
    for (let at = id; at !== undefined; at = parent.get(at)) {
      const name = label(byId.get(at));
      if (seen.has(name)) continue;
      seen.add(name);
      total.set(name, (total.get(name) ?? 0) + ms);
    }
  });
  const top = (map, n) => [...map].sort((a, b) => b[1] - a[1]).slice(0, n)
    .map(([name, ms]) => `${ms.toFixed(0).padStart(7)} ms  ${name}`).join('\n');
  console.error(`Self time:\n${top(self, 40)}\nTotal time:\n${top(total, 60)}`);
}

function summarize(samples) {
  return Object.fromEntries(Object.keys(samples[0]).map((key) => {
    const values = samples.map((sample) => sample[key]);
    if (typeof values[0] !== 'number') return [key, summarize(values)];
    assert(values.every(Number.isFinite), `Invalid metric: ${key}`);
    values.sort((a, b) => a - b);
    const middle = Math.floor(values.length / 2);
    const median = values.length % 2 ? values[middle] : (values[middle - 1] + values[middle]) / 2;
    return [key, { median, min: values[0], max: values.at(-1) }];
  }));
}

function domArtifact(path, state, position) {
  return `${path}.${state}-${position}.html.gz`;
}

async function compareTranscriptDOM(dom, baseline, candidate) {
  for (const [state, samples] of Object.entries(dom)) {
    for (const position of Object.keys(samples)) {
      const before = gunzipSync(await readFile(domArtifact(baseline, state, position)));
      const after = gunzipSync(await readFile(domArtifact(candidate, state, position)));
      if (before.equals(after)) continue;
      let at = 0;
      while (at < before.length && at < after.length && before[at] === after[at]) at++;
      const excerpt = (html) => html.subarray(Math.max(0, at - 40), at + 100).toString();
      assert.fail(`Transcript ${state} at ${position} differs at byte ${at}:\n` +
        `main: ${excerpt(before)}\nbranch: ${excerpt(after)}`);
    }
  }
}

async function main() {
  const { values } = parseArgs({ options: {
    dir: { type: 'string', default: 'dist-web' }, runs: { type: 'string', default: '5' },
    'transcript-dom': { type: 'string' },
    'transcript-dom-warm-all': { type: 'boolean', default: false },
    'transcript-dom-baseline': { type: 'string' },
    'heap-snapshot': { type: 'string' },
    'check-history': { type: 'boolean', default: false },
    'history-baseline': { type: 'string' },
    'check-first-press': { type: 'boolean', default: false },
    'scroll-probe': { type: 'boolean', default: false },
    'scroll-report': { type: 'boolean', default: false },
    'skip-read-through': { type: 'boolean', default: false },
    headed: { type: 'boolean', default: false },
    'startup-only': { type: 'boolean', default: false },
    'history-idle-ms': { type: 'string', default: '0' },
    out: { type: 'string', default: 'bench.json' }, profile: { type: 'string', default: '' }, trace: { type: 'string', default: '' },
  } });
  PROFILE = values.profile;
  TRACE = values.trace;
  const runs = Number(values.runs);
  assert(Number.isSafeInteger(runs) && runs >= 1, '--runs must be a positive integer');
  const startupOnly = values['startup-only'];
  const snapshotPrefix = values['heap-snapshot'];
  const domFile = values['transcript-dom'];
  const domBaselineFile = values['transcript-dom-baseline'];
  const checkDOM = Boolean(domFile);
  const warmDOM = values['transcript-dom-warm-all'];
  assert(!warmDOM || checkDOM, '--transcript-dom-warm-all needs --transcript-dom');
  const captureDOM = checkDOM ? (state, position, html) =>
    writeFile(domArtifact(domFile, state, position), gzipSync(html)) : null;
  assert(!domBaselineFile || checkDOM, '--transcript-dom-baseline needs --transcript-dom');
  assert(!checkDOM || (runs === 1 && !startupOnly && !snapshotPrefix && !values['check-history'] &&
    !values['check-first-press'] && !Number(values['history-idle-ms']) && !PROFILE && !TRACE),
  '--transcript-dom runs on its own with --runs 1');
  const checkHistoryParity = values['check-history'];
  const checkFirstPress = values['check-first-press'];
  const baselineFile = values['history-baseline'];
  assert(!baselineFile || (checkHistoryParity && runs === 1), '--history-baseline needs --check-history --runs 1');
  const baseline = baselineFile ? JSON.parse(await readFile(baselineFile, 'utf8')).samples[0].history_parity : null;
  assert(!baselineFile || baseline, 'Baseline must come from a --check-history run');
  const scrollReport = values['scroll-report'];
  const scrollProbe = scrollReport || values['scroll-probe'];
  const historyIdleMs = Number(values['history-idle-ms']);
  assert(!checkFirstPress || !(checkHistoryParity || snapshotPrefix || historyIdleMs || PROFILE || TRACE),
    '--check-first-press runs on its own');
  assert(Number.isSafeInteger(historyIdleMs) && historyIdleMs >= 0, '--history-idle-ms must be a nonnegative integer');
  assert(!(scrollProbe && (startupOnly || checkDOM || checkFirstPress || checkHistoryParity || snapshotPrefix || historyIdleMs || ((TRACE || PROFILE) && runs !== 1) || (TRACE && !scrollReport))), '--scroll-report --runs 1 is required to trace a scroll; --profile needs --runs 1');
  assert(!startupOnly || !(checkHistoryParity || checkFirstPress || historyIdleMs || PROFILE || TRACE), '--startup-only does not run the history or stream');
  assert(snapshotPrefix === undefined || (snapshotPrefix && runs === 1 && !startupOnly && !checkHistoryParity && !historyIdleMs && !PROFILE && !TRACE),
    '--heap-snapshot needs a path prefix and --runs 1, without other diagnostics');
  const { files, gateway } = await benchmarkGateway(values.dir, { turns: history(checkDOM) });
  const origin = await gateway.start();
  try {
    const skipReadThrough = values['skip-read-through'];
    const browser = await chromium.launch({ headless: !values.headed, args: ['--enable-precise-memory-info', ...(values.headed ? ['--enable-gpu-rasterization'] : [])] });
    try {
      const samples = [];
      for (let run = 1; run <= runs; run++) {
        console.error(`Companion benchmark: run ${run}/${runs}`);
        samples.push(await measure(browser, gateway, origin, files, { startupOnly, historyIdleMs, snapshotPrefix, checkHistoryParity, checkFirstPress, captureDOM, warmDOM, scrollProbe, scrollReport, skipReadThrough }));
      }
      const bundle = scriptSizes(files, files.keys());
      const result = {
        environment: { platform: platform(), release: release(), arch: arch(), cpu: cpus()[0]?.model,
          node: process.version, chromium: browser.version(), viewport: VIEWPORT },
        workload: { dir: values.dir, runs, startup_only: startupOnly, scroll_probe: scrollProbe, idle_ms: scrollProbe ? 0 : IDLE_MS,
          history_idle_ms: historyIdleMs, check_history: checkHistoryParity, check_first_press: checkFirstPress, transcript_dom_warm_all: warmDOM,
          history_rows: TURNS, skip_read_through: skipReadThrough, deltas: snapshotPrefix || checkFirstPress || checkDOM || scrollProbe ? 0 : DELTAS, delta_ms: DELTA_MS },
        // External JS only: the standalone HTML export embeds its own code.
        total_js: summarize([bundle]),
        metrics: summarize(samples.map(({ history_parity: _historyParity, fiber_census: _fiberCensus, transcript_dom: _transcriptDOM, ...timing }) => timing)),
        samples,
      };
      if (checkDOM) {
        const dom = samples[0].transcript_dom;
        await writeFile(domFile, JSON.stringify(dom, null, 2) + '\n');
        if (domBaselineFile) await compareTranscriptDOM(dom, domBaselineFile, domFile);
      }
      if (baseline) compareHistory(baseline, samples[0].history_parity);
      const json = `${JSON.stringify(result, null, 2)}\n`;
      await writeFile(values.out, json);
      process.stdout.write(json);
    } finally {
      await browser.close();
    }
  } finally {
    await gateway.close();
    if (gateway.unknown.size) console.error('Unmocked gateway routes:', [...gateway.unknown].join(', '));
  }
}

export async function benchmarkGateway(directory, { turns = history(false), title = TITLE, preloaded = false, time, transcriptSearch } = {}) {
  const [files, schema, attach, gatewayAnswers] = await Promise.all([
    readBuild(resolve(directory)), contractJson('schema/gateway.json'),
    contractJson('fixtures/attach-stream.json'), contractJson('fixtures/gateway-answers.json'),
  ]);
  const properties = schema.$defs.handshake.properties;
  const protocol = { protocol: properties.protocol.const, min_client: properties.min_client.const,
    min_gateway: properties.min_gateway.const, version: '0.0.0-bench', build: null };
  const templates = attach.compactions.find(({ name }) => name === 'text joins in the open step')?.log;
  if (!templates) throw new Error('Missing text delta fixture');
  return { files, gateway: makeGateway(protocol, gatewayAnswers.answers, templates, files,
    { turns, title, preloaded, time, transcriptSearch }) };
}

export const deltaToken = (index) => `bench-delta-${String(index).padStart(3, '0')}`;
export { DELTAS, LIVE, MACHINE, TITLE, VIEWPORT, history };

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) await main();
