// Keep a turn and its event streams through an idle, held or replaced HTTP router.
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { setTimeout as sleep } from "node:timers/promises";
import { protocol, until, withHost } from "./holding-fixture.mjs";

const full = process.argv.includes("--full");
const idle = Number(process.env.VIS_BROWSER_IDLE_SECONDS ?? 0);
const hold = Number(process.env.VIS_BROWSER_HOLD_SECONDS ?? 0);
const root = new URL(full ? "../target/web-full/" : "../target/web/", import.meta.url);
const script = await readFile(new URL("router.js", root), "utf8");
const terminal = ["turn.completed", "turn.cancelled", "turn.failed"];
let version = 0;

// Each stream must give the turn once, in order, from start to one terminal event.
function checkStream(name, state, tid) {
  assert.equal(state.error, undefined, `${name}: ${state.error}`);
  const rows = state.items;
  assert.ok(rows.length >= 2, `${name}: ${JSON.stringify(rows)}`);
  assert.equal(rows[0].type, "turn.started", `${name}: the first event is not the start.`);
  assert.equal(rows.filter(row => row.type === "turn.started").length, 1, `${name}: repeated start.`);
  assert.deepEqual(rows.filter(row => terminal.includes(row.type)).map(row => row.type), ["turn.completed"], name);
  assert.equal(rows.at(-1).type, "turn.completed", `${name}: an event follows the terminal event.`);
  assert.ok(rows.every(row => row.turn_id === tid), name);
  assert.ok(rows.every((row, i) => i === 0 || row.seq > rows[i - 1].seq), `${name}: an event was repeated or reordered.`);
}

await withHost(async ({ browser, token, calls, waiting, start, gateway, session, turn, end }) => {
  assert.equal(await start(), null);
  // Fetch and owner streams read /v1/events. An attach stream opens /v1/attach in
  // the owner page and attaches the session through the HTTP router.
  const open = async (name, sid, tid, mode) => browser.evaluate(`(async () => {
    const {openEvents} = await import('/page.js');
    const headers = {authorization: 'Bearer ${token}', 'x-vis-protocol': '${protocol}'};
    const attach = ${JSON.stringify(mode)} === 'attach';
    const start = ${JSON.stringify(mode)} === 'fetch' ? fetch : openEvents;
    const abort = new AbortController();
    const response = await start(attach ? '/v1/attach' : '/v1/events?sids=${sid}&replay=full', {
      signal: abort.signal, headers: {...headers, accept: 'text/event-stream'},
    });
    if (!response.ok) return response.status;
    const reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
    const state = window[${JSON.stringify(name)}] = {tid: ${JSON.stringify(tid)}, items: [], done: false,
      close: () => { abort.abort(); return reader.cancel().catch(() => {}); }};
    let buffer = '';
    async function next() {
      for (;;) {
        const at = buffer.indexOf('\\n\\n');
        if (at >= 0) {
          const line = buffer.slice(0, at).split('\\n').find(row => row.startsWith('data: '));
          buffer = buffer.slice(at + 2);
          if (line) return JSON.parse(line.slice(6));
          continue;
        }
        const {value, done} = await reader.read();
        if (done) return;
        buffer += value;
      }
    }
    if (attach) {
      const ready = await next();
      if (ready?.type !== 'stream.ready') throw new Error('No attach stream: ' + JSON.stringify(ready));
      const joined = await fetch('/v1/attach/' + encodeURIComponent(ready.stream_id), {method: 'POST',
        headers: {...headers, 'content-type': 'application/json'},
        body: JSON.stringify({attach: [{session_id: '${sid}', attach_id: 1}]})});
      if (joined.status !== 200) throw new Error('Attach refused: ' + joined.status);
    }
    state.finish = (async () => {
      try {
        for (;;) {
          const row = await next();
          if (!row) { state.error = 'The stream ended before the turn settled.'; return; }
          if (!row.turn_id) continue;
          state.items.push(row);
          if (row.turn_id === state.tid && ${JSON.stringify(terminal)}.includes(row.type)) return;
        }
      } catch (error) { state.error = String(error); }
      finally { state.done = true; abort.abort(); await reader.cancel().catch(() => {}); }
    })();
    return response.status;
  })()`);
  const result = name => browser.evaluate(`${name}.finish.then(() => ({items:${name}.items.filter(row => row.turn_id === ${name}.tid), error:${name}.error}))`);
  const held = async (sid, prompt) => {
    const tid = await turn(sid, prompt);
    await until(() => waiting.has(prompt), "The turn did not reach the provider.");
    return tid;
  };

  if (idle) {
    // The browser can stop the router while no request is open. The next request finds the page gateway.
    await sleep(idle * 1000);
    assert.equal((await gateway("/readyz"))[0], 200, "The gateway did not survive an idle router.");
    const sid = await session("Router idle");
    const prompt = "Hold after an idle router";
    const tid = await held(sid, prompt);
    assert.equal(await open("idle", sid, tid, "fetch"), 200);
    waiting.get(prompt)();
    await end(sid, tid, "completed");
    checkStream("idle Fetch stream", await result("idle"), tid);
    assert.equal(calls.get(prompt), 1);
  }

  if (hold) {
    // A silent provider holds the turn longer than a browser keeps an idle router.
    const sid = await session("Router hold");
    const prompt = "Hold a long turn through the HTTP router";
    const tid = await held(sid, prompt);
    assert.equal(await open("raw", sid, tid, "fetch"), 200);
    assert.equal(await open("owner", sid, tid, "owner"), 200);
    await sleep(hold * 1000);
    assert.equal(await browser.evaluate("raw.done"), false, "The browser closed the Fetch event stream.");
    assert.equal((await gateway("/readyz"))[0], 200, "The HTTP router did not survive the hold.");
    waiting.get(prompt)();
    await end(sid, tid, "completed");
    const [raw, owner] = [await result("raw"), await result("owner")];
    checkStream("held Fetch stream", raw, tid);
    checkStream("held owner stream", owner, tid);
    assert.deepEqual(raw.items.map(row => row.seq), owner.items.map(row => row.seq), "The two streams disagree.");
    assert.equal(calls.get(prompt), 1);
  }

  const sid = await session("Router lifetime");
  const prompt = "Hold through HTTP router replacement";
  assert.equal(await open("attached", sid, null, "attach"), 200);
  const tid = await held(sid, prompt);
  await browser.evaluate(`attached.tid = ${JSON.stringify(tid)}; void 0`);
  assert.equal(await open("direct", sid, tid, "owner"), 200);
  await until(() => browser.evaluate("direct.items.some(row => row.type === 'turn.started')"), "No start event.");
  await browser.evaluate("window.oldRouter = navigator.serviceWorker.controller; void 0");
  if (!process.env.VIS_BROWSER) await browser.restartRouter();
  else {
    // Neither portable driver stops one Service Worker. Activate a new router build instead.
    version++;
    await browser.evaluate(`(async () => {
      const registration = await navigator.serviceWorker.getRegistration();
      await registration.update();
      const next = registration.installing || registration.waiting;
      if (!next) throw new Error('No new HTTP router.');
      if (next.state !== 'installed') await new Promise((resolve, reject) => {
        function installed() {
          if (next.state === 'installed') resolve();
          if (next.state === 'redundant') reject(new Error('The new router did not install.'));
        }
        next.addEventListener('statechange', installed);
        installed();
      });
      next.postMessage({type:'vis-activate'});
    })()`);
    await until(() => browser.evaluate("navigator.serviceWorker.controller !== oldRouter"), "No new router controls the page.");
  }
  assert.equal((await gateway("/readyz"))[0], 200, "The new router did not find the live gateway.");
  waiting.get(prompt)();
  await end(sid, tid, "completed");
  const [direct, attached] = [await result("direct"), await result("attached")];
  checkStream("owner stream across router replacement", direct, tid);
  checkStream("attach stream across router replacement", attached, tid);
  assert.deepEqual(attached.items.map(row => row.seq), direct.items.map(row => row.seq), "The attach stream disagrees.");
  assert.equal(calls.get(prompt), 1, "The new router ran the admitted turn again.");
  console.log(`${browser.version}: ${full ? "vis" : "vis-micro"}: idle ${idle}s, held ${hold}s, same turn, events and attach streams across router stop and replacement`);
}, {full, assets(req, res) {
  if (req.url !== "/router.js") return false;
  res.writeHead(200, {"content-type":"text/javascript", "cache-control":"no-store"});
  res.end(`${script}\n// Router fixture build ${version}\n`);
  return true;
}});
