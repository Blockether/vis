// Use the production Service Worker, lazy routes and OPFS worker.
import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { createServer } from "node:http";
import { openBrowser } from "./chromium.mjs";
import { serveDemo, listen } from "./serve.mjs";

const token = "browser-attach-fixture-token";
const protocol = JSON.stringify(process.env.VIS_BROWSER_ATTACH_PROTOCOL ?? "24");
const sid = "00000000-0000-4000-8000-000000000033";
const routes = [];
const server = createServer((req, res) => {
  if (req.url?.startsWith("/pkg/routes-")) routes.push(req.url);
  return serveDemo(req, res);
});
const home = await mkdtemp(join(tmpdir(), "vis-browser-attach-"));
let browser;
try {
  const port = await listen(server, 0);
  browser = await openBrowser(home, `http://127.0.0.1:${port}/`);
  const health = await browser.evaluate(`(async () => {
    await import('/page.js').then(m => m.start(${JSON.stringify(token)}, true));
    const response = await fetch('/healthz');
    return response.status;
  })()`);
  assert.equal(health, 200);
  assert.deepEqual(routes, [], "Start and health must not load the route module.");
  const result = await browser.evaluate(String.raw`(async () => {
    const sid = '${sid}';
    const workspace = '00000000-0000-4000-8000-000000000034';
    const turn = '00000000-0000-4000-8000-000000000035';
    const {storagePort, connectStore} = await import('/storage.js');
    const store = connectStore(storagePort());
    const seed = await store.call(JSON.stringify({op:'sql', statements:[
      {sql:'INSERT INTO workspace (id,repo_id,root,created_at) VALUES (?1,?2,?3,1)',
        values:[workspace,'fixture','/workspace']},
      {sql:'INSERT INTO session_soul (id,created_at,claimed_at) VALUES (?1,1,1)', values:[sid]},
      {sql:'INSERT INTO session_state (id,session_soul_id,workspace_id,title,version,created_at) VALUES (?1,?1,?2,?3,0,1)',
        values:[sid,workspace,'Initial session']},
    ]}));
    if (!Array.isArray(JSON.parse(seed).ok)) throw new Error('OPFS seed failed: ' + seed);
    async function sql(op, statements) {
      const answer = JSON.parse(await store.call(JSON.stringify({op, statements})));
      if (!Array.isArray(answer.ok)) throw new Error('OPFS fixture failed: ' + JSON.stringify(answer));
    }
    await sql('sidecar', [
      {sql:'INSERT INTO event_cursor VALUES (?1,1,0)', values:[sid]},
      {sql:'INSERT INTO event_row VALUES (?1,1,?2)', values:[sid,JSON.stringify({
        schema:1,type:'turn.started',session_id:sid,turn_id:turn,seq:1,ts:1,request:'Continue later',_store:true,
      }) + '\n']},
    ]);
    const call = (path, method, data) => fetch(path, {method,
      signal: AbortSignal.timeout(12000),
      headers: {authorization: 'Bearer ${token}', 'x-vis-protocol': ${protocol},
        ...(data === undefined ? {accept:'text/event-stream'} : {'content-type':'application/json'})},
      body: data === undefined ? undefined : JSON.stringify(data)});
    const response = await call('/v1/attach', 'GET');
    if (response.status !== 200 || !response.headers.get('content-type')?.startsWith('text/event-stream'))
      throw new Error('Attach did not open: ' + response.status + ' ' + await response.text());
    const reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
    let buffer = '';
    async function next() {
      for (;;) {
        const at = buffer.indexOf('\n\n');
        if (at >= 0) {
          const frame = buffer.slice(0, at);
          buffer = buffer.slice(at + 2);
          const data = frame.split('\n').find(line => line.startsWith('data: '));
          if (data) return JSON.parse(data.slice(6));
          continue;
        }
        const {value, done} = await reader.read();
        if (done) throw new Error('Attach ended early.');
        buffer += value;
      }
    }
    const ready = await next();
    const path = '/v1/attach/' + encodeURIComponent(ready.stream_id);
    const post = async body => {
      const res = await call(path, 'POST', body);
      return [res.status, await res.json()];
    };
    const attach = id => post({attach:[{session_id:sid, attach_id:id}]});
    const title = text => call('/v1/sessions/' + sid, 'PATCH', {title:text});
    try {
      const joined = await attach(1);
      const snapshot = await next();
      const firstPatch = (await title('Live title')).status;
      let live;
      do { live = await next(); } while (live.type === 'session.detail');
      const left = await post({detach:[sid]});
      const hiddenPatch = (await title('Detached title')).status;
      await sql('sql', [{sql:"INSERT INTO gateway_pending_turn(turn_id,session_id,kind,position,payload,updated_at) VALUES(?1,?2,'parked',1,vis_pack_doc(?3),1)",
        values:[turn,sid,JSON.stringify({version:1,value:{format:'browser-text-park-1'}})]}]);
      const rejoined = await attach(2);
      let resnapshot;
      do { resnapshot = await next(); } while (resnapshot.type === 'session.detail');
      await reader.cancel();
      reader.releaseLock();
      let closed;
      for (let i=0; i<10; i++) {
        closed = (await post({detach:[sid]}))[0];
        if (closed === 404) break;
        await new Promise(resolve => setTimeout(resolve, 20));
      }
      return {ready,joined,snapshot,firstPatch,live,left,hiddenPatch,rejoined,resnapshot,closed};
    } finally {
      store.close();
      if (response.body.locked) await reader.cancel();
    }
  })()`);
  const {ready, joined, snapshot, firstPatch, live, left, hiddenPatch, rejoined, resnapshot, closed} = result;
  assert.equal(ready.type, "stream.ready");
  assert.match(ready.stream_id, /^[A-Za-z0-9_-]{22}$/);
  assert.deepEqual(joined, [200, {attached:[{session_id:sid, attach_id:1}], detached:[], missing:[]}]);
  assert.deepEqual([snapshot.type, snapshot.session_id, snapshot.attach_id], ["session.attached", sid, 1]);
  assert.equal(snapshot.turn.turn_id, "00000000-0000-4000-8000-000000000035");
  assert.equal(firstPatch, 200);
  assert.deepEqual([live.type, live.title], ["session.title_updated", "Live title"]);
  assert.deepEqual(left, [200, {attached:[], detached:[sid], missing:[]}]);
  assert.equal(hiddenPatch, 200);
  assert.deepEqual(rejoined, [200, {attached:[{session_id:sid, attach_id:2}], detached:[], missing:[]}]);
  assert.deepEqual([resnapshot.type, resnapshot.attach_id], ["session.attached", 2]);
  assert.equal(resnapshot.turn, null, "The hydrated mirror clears the parked publisher.");
  assert.equal(closed, 404, "Cancel drops the stream registry entry.");
  assert.equal(routes.length, 1, "Attach loads one secondary module in the same instance.");
  console.log(`${browser.version}: lazy attach, live update, detach, reattach and cleanup passed.`);
} finally {
  await browser?.close();
  server.closeAllConnections();
  server.close();
  await rm(home, {recursive:true, force:true});
}
