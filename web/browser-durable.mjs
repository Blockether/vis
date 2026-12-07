// Use the production Service Worker and the official OPFS worker.
import assert from "node:assert/strict";
import { mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { openBrowser } from "./chromium.mjs";
import { createServer } from "node:http";
import { createHash } from "node:crypto";
import { gunzipSync, zstdCompressSync, zstdDecompressSync } from "node:zlib";
import { DatabaseSync } from "node:sqlite";
import { serveDemo, listen } from "./serve.mjs";

const token = "browser-durable-fixture-token";
const sid = "00000000-0000-4000-8000-000000000033";
const workspace = "00000000-0000-4000-8000-000000000034";
const bootSession = "00000000-0000-4000-8000-000000000061";
const bootTurn = "00000000-0000-4000-8000-000000000062";
const bootWorkspace = "00000000-0000-4000-8000-000000000063";
const openapiCalls = [];
const yamlCalls = [];
const routeCalls = [];
// The generation-27 store that the native upgrade test also uses.
const gen27 = zstdDecompressSync(await readFile(new URL(
  "../crates/store/vis-store-sqlite/tests/fixtures/generation-27.db.zst", import.meta.url)));
const statsSql = `SELECT session_soul_id,turn_count,answer_count,last_status,latest_turn_at
  FROM session_turn_stats ORDER BY session_soul_id`;
const server = createServer((req, res) => {
  if (req.url === "/store-gen27.db") {
    return res.writeHead(200, {"Content-Type": "application/octet-stream"}).end(gen27);
  }
  if (req.url === "/seed-gen27.js") {
    return res.writeHead(200, {"Content-Type": "text/javascript"}).end(`
      import sqliteInit from './sqlite/index.mjs';
      const sqlite = await sqliteInit();
      const pool = await sqlite.installOpfsSAHPoolVfs({name: 'vis-opfs', directory: '.vis-store'});
      await pool.importDb('/store.db', await (await fetch('/store-gen27.db')).arrayBuffer());
      pool.pauseVfs();
      self.postMessage(true);
    `);
  }
  if (req.url?.startsWith("/openapi.json.gz?")) openapiCalls.push(req.url);
  if (req.url?.startsWith("/pkg/browser_yaml")) yamlCalls.push(req.url);
  if (req.url?.startsWith("/pkg/routes-")) routeCalls.push(req.url);
  return serveDemo(req, res);
});
const home = await mkdtemp(join(tmpdir(), "vis-browser-durable-"));
const origin = `http://127.0.0.1:${await listen(server, 0)}`;
let browser, project, automation;

async function start() {
  await browser.evaluate(`(async () => {
    await import('/page.js').then(m => m.start(${JSON.stringify(token)}, true));
    const headers = {authorization: 'Bearer ${token}', 'x-vis-protocol': '24'};
    window.call = (path, method, data, extra = {}) => fetch(path, {method,
      signal: AbortSignal.timeout(6000),
      headers: {...headers, ...(data === undefined ? {} : {'content-type': 'application/json'}), ...extra},
      body: data === undefined ? undefined : JSON.stringify(data)});
  })()`);
}

async function gateway(path, method = "GET", body, headers) {
  return browser.evaluate(`call(${JSON.stringify(path)}, ${JSON.stringify(method)}, ${JSON.stringify(body)}, ${JSON.stringify(headers)})
    .then(async r => [r.status, await r.json()])`);
}

async function stateClient(owner) {
  const [status, row] = await gateway("/v1/clients", "POST", {kind: "sdk", name: owner});
  assert.equal(status, 200, JSON.stringify(row));
  return {"x-vis-client-id": row.client_id};
}

async function title(value) {
  const [status, response] = await gateway(`/v1/sessions/${sid}`, "PATCH", { title: value });
  assert.equal(status, 200, JSON.stringify(response));
  assert.equal(response.title, value);
}

async function watch(last) {
  return browser.evaluate(`(async () => {
    const response = await call('/v1/events?sids=${sid}&replay=full', 'GET', undefined,
      {'last-event-id': ${JSON.stringify(String(last))}, accept: 'text/event-stream'});
    if (response.status !== 200 || !response.headers.get('content-type')?.startsWith('text/event-stream'))
      throw new Error('Expected SSE: ' + response.status + ' ' + await response.text());
    const reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
    const items = [];
    let buffer = '';
    try {
      for (;;) {
        const { value, done } = await reader.read();
        if (done) throw new Error('SSE closed before the title event.');
        buffer += value;
        let at;
        while ((at = buffer.indexOf('\\n\\n')) >= 0) {
          const frame = buffer.slice(0, at);
          buffer = buffer.slice(at + 2);
          const data = frame.split('\\n').find(line => line.startsWith('data: '));
          if (!data) continue;
          const event = JSON.parse(data.slice(6));
          items.push(event);
          if (event.type === 'session.title_updated') {
            return {items, id: frame.split('\\n').find(line => line.startsWith('id: '))?.slice(4)};
          }
        }
      }
    } finally { await reader.cancel(); reader.releaseLock(); }
  })()`);
}

const storage = async (op, sql, values) => browser.evaluate(`(async () => {
  const {storagePort, connectStore} = await import('/storage.js');
  const store = connectStore(storagePort());
  try {
    return JSON.parse(await store.call(JSON.stringify({op:${JSON.stringify(op)},statements:[{
      sql:${JSON.stringify(sql)},values:${JSON.stringify(values)},
    }]})));
  } finally { store.close(); }
})()`);

async function seed() {
  return browser.evaluate(`(async () => {
    const {storagePort, connectStore} = await import('/storage.js');
    // Start from rows a native workspace host would supply. No seed API is shipped.
    const store = connectStore(storagePort());
    try {
      return JSON.parse(await store.call(JSON.stringify({op:'sql', statements:[
        {sql:'SELECT generation FROM vis_schema WHERE id=1', values:[]},
        {sql:'INSERT INTO workspace (id,repo_id,root,created_at) VALUES (?1,?2,?3,?4)',
          values:['${workspace}', 'fixture', '/workspace', 1]},
        {sql:'INSERT INTO session_soul (id,created_at,claimed_at) VALUES (?1,1,1)', values:['${sid}']},
        {sql:'INSERT INTO session_state (id,session_soul_id,workspace_id,title,version,created_at) VALUES (?1,?1,?2,?3,0,1)',
          values:['${sid}', '${workspace}', 'Initial session']},
        {sql:'INSERT INTO workspace (id,repo_id,root,created_at) VALUES (?1,?2,?3,?4)',
          values:['${bootWorkspace}', 'boot-fixture', '/boot-workspace', 1]},
        {sql:'INSERT INTO session_soul (id,created_at,claimed_at) VALUES (?1,1,1)', values:['${bootSession}']},
        {sql:'INSERT INTO session_state (id,session_soul_id,workspace_id,title,version,created_at) VALUES (?1,?1,?2,?3,0,1)',
          values:['${bootSession}', '${bootWorkspace}', 'Temporary automation session']},
        {sql:'INSERT INTO session_turn_soul(id,session_state_id,position,created_at) VALUES(?1,?2,1,1)',
          values:['${bootTurn}', '${bootSession}']},
        {sql:"INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at) VALUES(?1,?1,0,'done',1)",
          values:['${bootTurn}']},
        {sql:"INSERT INTO automation(id,name,enabled,definition,created_at,updated_at) VALUES('boot','Boot',0,?1,1,1)",
          values:[JSON.stringify({target:{mode:'temporary'}})]},
        {sql:"INSERT INTO automation_run(id,automation_id,trigger_kind,trigger_key,status,created_at,session_id,turn_id) VALUES('boot-run','boot','manual','boot','running',1,?1,?2)",
          values:['${bootSession}', '${bootTurn}']},
      ]})));
    } finally { store.close(); }
  })()`);
}

async function automationResult() {
  const [status, wire] = await gateway(`/v1/automations/runs?automation_id=${automation}`);
  assert.equal(status, 200, JSON.stringify(wire));
  return wire.runs[0];
}

async function installAuthoredConfig() {
  const path = "/.vis/config.yml";
  const source = "# Authored settings\nagent_name: YAML agent\n";
  return browser.evaluate(`(async () => {
    const {storagePort, connectStore} = await import('/storage.js');
    const store = connectStore(storagePort());
    try {
      const paths = [${JSON.stringify(path)}];
      const edit = { path: paths[0], text: ${JSON.stringify(source)} };
      const write = () => store.call(JSON.stringify({op:'config', paths, expected:{}, edit})).then(JSON.parse);
      return [await write(), await write()];
    } finally { store.close(); }
  })()`);
}

async function projectSetting(action, value) {
  const scope = `scope=project&target_id=${encodeURIComponent(project)}`;
  if (!action) return gateway(`/v1/settings/provider_fallback?${scope}`);
  return gateway(`/v1/settings?${scope}`, "POST", { id: "provider_fallback", action, value });
}

async function persisted(expected) {
  const [status, setting] = await gateway("/v1/settings/agent_name");
  assert.equal(status, 200, JSON.stringify(setting));
  assert.equal(setting.value, "Durable agent");
  assert.equal(setting.inherited_value, "YAML agent");
  const [toggleStatus, toggle] = await projectSetting();
  assert.equal(toggleStatus, 200, JSON.stringify(toggle));
  assert.equal(toggle.enabled, false);
  assert.equal(toggle.inherited_value, true);
  const [sessionStatus, session] = await gateway(`/v1/sessions/${sid}`);
  assert.equal(sessionStatus, 200, JSON.stringify(session));
  assert.equal(session.title, expected);
  const [listStatus, list] = await gateway("/v1/sessions");
  assert.equal(listStatus, 200);
  assert.equal(list.overview.project_count, 1);
  const [projectStatus, row] = await gateway(`/v1/projects/${project}`);
  assert.equal(projectStatus, 200);
  assert.equal(row.workspace_root, "/workspace");
}

// Like Vis and the native store, the browser store upgrades a generation 27 store in place.
async function checkUpgrade() {
  const fixtureDir = await mkdtemp(join(tmpdir(), "vis-browser-gen27-"));
  const upgradeHome = await mkdtemp(join(tmpdir(), "vis-browser-upgrade-"));
  try {
    const file = join(fixtureDir, "store.db");
    await writeFile(file, gen27);
    const old = new DatabaseSync(file, {readOnly: true});
    const before = {
      generation: old.prepare("SELECT generation FROM vis_schema WHERE id=1").get().generation,
      stats: old.prepare(statsSql).all().map(row => ({...row})),
    };
    old.close();
    assert.equal(before.generation, 27);
    assert.equal(before.stats.length, 2);
    browser = await openBrowser(upgradeHome, `${origin}/`);
    await browser.evaluate(`(async () => {
      const worker = new Worker('/seed-gen27.js', {type: 'module'});
      try {
        await new Promise((resolve, reject) => {
          worker.onmessage = resolve;
          worker.onerror = event => reject(new Error(event.message));
        });
      } finally { worker.terminate(); }
    })()`);
    assert.deepEqual(await storage("sql", "SELECT generation FROM vis_schema WHERE id=1", []),
      {ok: [[{generation: 28}]]});
    assert.deepEqual(await storage("sql", statsSql, []), {ok: [before.stats]});
    assert.deepEqual(await storage("sql",
      "SELECT name FROM sqlite_schema WHERE name='idx_session_turn_state_running'", []),
      {ok: [[{name: "idx_session_turn_state_running"}]]});
  } finally {
    await browser?.close();
    browser = undefined;
    await rm(upgradeHome, {recursive: true, force: true});
    await rm(fixtureDir, {recursive: true, force: true});
  }
}

try {
  await checkUpgrade();
  browser = await openBrowser(home, `${origin}/`);
  assert.deepEqual(await seed(), {ok: [[{generation: 28}], ...Array.from({length: 10}, () => [])]});
  await start();
  assert.deepEqual(openapiCalls, [], "The boot path does not fetch OpenAPI.");
  // The initial timer settles the saved turn before a route can load the second module.
  assert.deepEqual(await storage("sql", "SELECT status,session_id FROM automation_run WHERE id='boot-run'", []),
    {ok: [[{status: "completed", session_id: null}]]});
  assert.deepEqual(await storage("sql", "SELECT id FROM session_soul WHERE id=?1", [bootSession]), {ok: [[]]});
  await storage("sql", "DELETE FROM automation WHERE id='boot'", []);
  await storage("sql", "DELETE FROM workspace WHERE id=?1", [bootWorkspace]);
  assert.deepEqual(await browser.evaluate(`(async () => {
    const results = await Promise.all([
      fetch('/healthz'), call('/readyz'),
      call('/v1/mcp/servers', 'OPTIONS'),
    ]);
    await Promise.all(results.map(value => value.body?.cancel()));
    return results.map(value => value.status);
  })()`), [200, 200, 204]);
  assert.deepEqual(routeCalls, [], "The boot routes do not fetch the route module.");
  assert.deepEqual(await browser.evaluate(`(async () => {
    const results = await Promise.all([call('/v1/attach?fleet=true'), call('/v1/events?sids=${sid}')]);
    await Promise.all(results.map(value => value.body?.cancel()));
    return results.map(value => value.status);
  })()`), [200, 200]);
  assert.equal(routeCalls.length, 1, "Event routes load the same secondary module.");
  assert.deepEqual(await browser.evaluate(`Promise.all([
    fetch('/v1/sessions', {headers: {'x-vis-protocol': '24'}}), call('/v1/sessions'),
  ]).then(responses => responses.map(response => response.status))`), [401, 200]);
  assert.equal(routeCalls.length, 1, "The session list reuses the event route module.");
  const expected = gunzipSync(await readFile(new URL("../target/web/openapi.json.gz", import.meta.url)));
  const etag = '"' + createHash("sha256").update(expected).digest("hex").slice(0, 32) + '"';
  const [docs, mcp, settings] = await browser.evaluate(`Promise.all([
    call('/openapi.json', 'GET').then(async r =>
      [r.status, r.headers.get('etag'), r.headers.get('content-encoding'), await r.text()]),
    call('/v1/mcp/servers').then(async r => [r.status, await r.json()]),
    Promise.all([call('/v1/settings'), call('/v1/settings/agent_name'),
      fetch('/v1/settings', {headers: {'x-vis-protocol': '24'}})])
      .then(async replies => {
        await Promise.all(replies.map(value => value.body?.cancel()));
        return replies.map(value => value.status);
      }),
  ])`);
  assert.deepEqual(mcp, [200, { servers: [] }]);
  assert.deepEqual(settings, [200, 200, 401]);
  assert.equal(routeCalls.length, 1, "Concurrent routes load one module.");
  assert.deepEqual(docs, [200, etag, null, expected.toString()]);
  assert.deepEqual(openapiCalls, [`/openapi.json.gz?v=${encodeURIComponent(etag)}`]);
  const cached = await browser.evaluate(`call('/openapi.json', 'GET', undefined,
    {'if-none-match': ${JSON.stringify(etag)}}).then(async r => [r.status, (await r.arrayBuffer()).byteLength])`);
  assert.deepEqual(cached, [304, 0]);
  assert.equal(openapiCalls.length, 1, "A 304 does not fetch OpenAPI.");
  assert.equal(routeCalls.length, 1, "Later routes reuse the module.");
  assert.deepEqual(await installAuthoredConfig(), [{ ok: null }, { error: "conflict" }]);
  assert.deepEqual(yamlCalls, [], "The boot path does not fetch the YAML codec.");
  const [authoredStatus, authored] = await gateway("/v1/settings/agent_name");
  assert.equal(authoredStatus, 200, JSON.stringify(authored));
  assert.equal(authored.value, "YAML agent");
  assert.equal(yamlCalls.length, 2);
  assert.equal(yamlCalls[0], "/pkg/browser_yaml.js");
  assert.match(yamlCalls[1], /^\/pkg\/browser_yaml_bg\.wasm\?v=[0-9a-f]{64}$/);
  const [status, setting] = await gateway("/v1/settings", "POST", { id: "agent_name", action: "value", value: "Durable agent" });
  assert.equal(status, 200, JSON.stringify(setting));
  const [projectStatus, row] = await gateway("/v1/projects/actions/ensure", "POST", { root: "/workspace" });
  assert.equal(projectStatus, 200, JSON.stringify(row));
  assert.equal(row.name, "workspace");
  project = row.id;
  const [toggleStatus, toggle] = await projectSetting("value", false);
  assert.equal(toggleStatus, 200, JSON.stringify(toggle));
  const [ensureStatus, again] = await gateway("/v1/projects/actions/ensure", "POST", { root: "/workspace", name: "Unused" });
  assert.equal(ensureStatus, 200);
  assert.equal(again.id, project);
  const [autoStatus, definition] = await gateway("/v1/automations", "POST", {
    name: "Once in OPFS", prompt: "Stored result", deliver_only: true,
    triggers: [{kind: "once", at: Date.now() + 2000}],
    target: {mode: "session", session_id: sid}, delivery: {push: false},
  });
  assert.equal(autoStatus, 200, JSON.stringify(definition));
  assert.equal(definition.enabled, true);
  automation = definition.id;
  for (let tries = 0; (await automationResult())?.status !== "completed"; tries++) {
    assert.ok(tries < 30, "The browser timer did not settle the due automation");
    await new Promise(resolve => setTimeout(resolve, 200));
  }
  assert.equal((await automationResult()).answer, "Stored result");
  const alpha = await stateClient("alpha");
  const beta = await stateClient("beta");
  const state = "/v1/state/alpha";
  assert.equal((await gateway(state, "GET", undefined, beta))[0], 403);
  assert.deepEqual(await gateway(`${state}/none`, "GET", undefined, alpha), [200, {found: false, value: null}]);
  assert.deepEqual(await gateway(`${state}/none`, "PUT", {value: null}, alpha), [200, {value: null}]);
  assert.deepEqual(await gateway(`${state}/actions/update`, "POST", {values: {n: 2, flag: false}}, alpha), [200, {value: null}]);
  const machineOrder = ids => gateway("/v1/machines/order", "POST", {machine_ids: ids});
  const [orderStatus, order] = await machineOrder(["z", "m", "z"]);
  assert.equal(orderStatus, 200, JSON.stringify(order));
  assert.equal(order.machine_ids.length, 3);
  assert.deepEqual(order.machine_ids.slice(1), ["m", "z"]);
  const mark = seen_answers => gateway(`/v1/sessions/${sid}/read`, "PUT", {seen_answers});
  assert.deepEqual(await mark(2), [200, {session_id: sid, reader: "local", seen_answers: 2, is_unread: false}]);
  assert.deepEqual(await gateway(`/v1/sessions/${sid}/artifacts`), [200, {artifacts: []}]);
  await title("First title");
  const first = await watch(0);
  assert.equal(first.id, "1");
  assert.equal(first.items.at(-1).title, "First title");
  await title("Second title");
  assert.deepEqual(await gateway(`/v1/sessions/${sid}/suggest?kind=file`), [409, {
    error:{type:"workspace-unavailable", message:"Session workspace is unavailable."},
  }]);
  assert.deepEqual(await gateway("/v1/runtimes"), [200,{runtimes:[]}]);
  assert.deepEqual(await gateway(`/v1/sessions/${sid}/fs/file?path=missing.txt`), [409, {
    error:{type:"workspace-unavailable", message:"Session workspace is unavailable."},
  }]);
  assert.deepEqual(await gateway(`/v1/sessions/${sid}/fs/actions/exists`, "POST", {path:"missing.txt"}, alpha), [409, {
    error:{type:"workspace-unavailable", message:"SDK request refused"},
  }]);
  assert.deepEqual(await gateway('/v1/sessions/00000000-0000-4000-8000-000000000039/fs/actions/exists', "POST", {path:"missing.txt"}, alpha), [404, {
    error:{type:"session-not-found", message:"No such session.", is_public:true},
  }]);
  const brand = {name:"Browser fixture"};
  assert.deepEqual(await gateway("/v1/web/brand", "PUT", brand), [200,brand]);

  const [recurringStatus, recurring] = await gateway("/v1/automations", "POST", {
    name: "Catch up after sleep", prompt: "Stored after sleep", deliver_only: true,
    triggers: [{kind: "every", seconds: 60}],
    target: {mode: "session", session_id: sid}, delivery: {push: false},
  });
  assert.equal(recurringStatus, 200, JSON.stringify(recurring));
  const packageDigest = "a".repeat(64);
  assert.deepEqual(await storage("sql", "UPDATE session_soul SET runtime_artifact_digest=?2 WHERE id=?1", [sid,`0.5.52/${packageDigest}`]), {ok:[[]]});
  const [, sessionForRun] = await gateway(`/v1/sessions/${sid}`);
  assert.deepEqual(await gateway(`/v1/sessions/${sid}/run`, "POST", {code:"test"}), [409, {
    error:{type:"runtime-package-unavailable", is_public:true, runtime_id:sessionForRun.runtime_id,
      message:`Install runtime ${sessionForRun.runtime_id} with digest ${packageDigest} to use this session.`},
  }]);
  await storage("sql", "UPDATE session_soul SET runtime_artifact_digest=NULL WHERE id=?1", [sid]);
  const scheduled = async () => (await storage("sidecar", "SELECT at FROM automation_clock WHERE id=1", [])).ok?.[0]?.[0]?.at;
  for (let tries = 0; (await scheduled() ?? 0) < recurring.created_at; tries++) {
    assert.ok(tries < 60, "The scheduler must save a pass with a pending interval.");
    await new Promise(resolve => setTimeout(resolve, 100));
  }
  await browser.restartWorker();
  const offline = await browser.evaluate(`(async () => ({controlled:Boolean(navigator.serviceWorker.controller),
    status:await fetch('/healthz').then(r => r.status)}))()`);
  assert.equal(offline.status, offline.controlled ? 503 : 404,
    "The stopped worker must not retain the old gateway instance.");
  // Place the next due time after the last pass with the worker stopped.
  const checkpoint = await scheduled();
  assert.ok(checkpoint >= recurring.created_at);
  const due = checkpoint + 1;
  const anchor = due - 60_000;
  const aged = await storage("sql", "UPDATE automation SET created_at=?1 WHERE id=?2 RETURNING created_at", [anchor, recurring.id]);
  assert.deepEqual(aged, {ok: [[{created_at: anchor}]]});
  await new Promise(resolve => setTimeout(resolve, Math.max(0, due + 1 - Date.now())));
  await start();
  assert.deepEqual(await gateway("/v1/web/brand"), [200,brand]);
  const [restoredStatus, restoredRuns] = await gateway(`/v1/automations/runs?automation_id=${recurring.id}`);
  assert.equal(restoredStatus, 200, JSON.stringify(restoredRuns));
  assert.equal(restoredRuns.runs.length, 1);
  assert.equal(restoredRuns.runs[0].trigger, "every");
  assert.equal(restoredRuns.runs[0].scheduled_at, due);
  await persisted("Second title");
  assert.deepEqual(await machineOrder(["a"]), [200, {machine_ids: [...order.machine_ids, "a"]}]);
  assert.deepEqual(await mark(1), [200, {session_id: sid, reader: "local", seen_answers: 2, is_unread: false}]);
  assert.equal((await gateway(state, "GET", undefined, alpha))[0], 403, "Leases do not survive restart.");
  const resumed = await stateClient("alpha");
  assert.deepEqual(await gateway(state, "GET", undefined, resumed), [200, {value: {n: 2, flag: false, none: null}}]);
  assert.deepEqual(await gateway(`${state}/none`, "GET", undefined, resumed), [200, {found: true, value: null}]);
  const pop = () => gateway(`${state}/actions/pop`, "POST", {key: "n", default: "missing"}, resumed);
  assert.deepEqual((await Promise.all([pop(), pop()])).map(([, row]) => row.value).sort(), [2, "missing"]);
  assert.deepEqual(await gateway(`${state}/flag`, "DELETE", undefined, resumed), [200, {value: null}]);
  assert.deepEqual(await gateway(state, "GET", undefined, resumed), [200, {value: {none: null}}]);
  assert.deepEqual(await gateway(`${state}/actions/clear`, "POST", {}, resumed), [200, {value: null}]);
  assert.deepEqual(await gateway(state, "GET", undefined, resumed), [200, {value: {}}]);
  const [descriptionStatus, description] = await gateway(`/v1/automations/${automation}`);
  assert.equal(descriptionStatus, 200, JSON.stringify(description));
  assert.equal(description.last_run.answer, "Stored result");
  const second = await watch(first.id);
  assert.equal(second.id, "2");
  assert.deepEqual(second.items.filter(event => event.type === "session.title_updated").map(event => event.title),
    ["Second title"]);

  // A new document must reopen its dedicated OPFS worker as well.
  // A fresh navigation must still open the same OPFS database.
  if (process.env.VIS_BROWSER === "firefox") {
    await browser.call("Page.navigate", {url:`${origin}/?document=2`});
  } else {
    await browser.evaluate("setTimeout(() => location.reload(), 0)");
  }
  // Wait for the old document to be replaced, not just for readyState in that document.
  for (let tries = 0; await browser.evaluate("document.readyState !== 'complete' || Boolean(window.call)"); tries++) {
    assert.ok(tries < 100, "Chromium did not reload the page");
    await new Promise(resolve => setTimeout(resolve, 50));
  }
  await start();
  await persisted("Second title");
  assert.equal((await watch(first.id)).id, "2");
  const [inheritStatus, inherit] = await projectSetting("inherit");
  assert.equal(inheritStatus, 200, JSON.stringify(inherit));
  const [toggleStatusAfter, toggleAfter] = await projectSetting();
  assert.equal(toggleStatusAfter, 200, JSON.stringify(toggleAfter));
  assert.equal(toggleAfter.enabled, true);
  const tid = "00000000-0000-4000-8000-000000000035";
  const iid = "00000000-0000-4000-8000-000000000036";
  const next = "00000000-0000-4000-8000-000000000037";
  const content = "Browser inline artifact";
  const packed = zstdCompressSync(Buffer.from(content)).toString("hex");
  const add = async (sql, values) => assert.deepEqual(await storage("sql", sql, values), {ok:[[]]});
  await add("INSERT INTO session_turn_soul(id,session_state_id,position,created_at,user_request) VALUES(?1,?2,1,1,vis_pack_text('Scoped artifact request'))", [tid,sid]);
  await add("INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,iteration_count,created_at) VALUES(?1,?1,0,'done',2,1)", [tid]);
  const step = "INSERT INTO session_turn_iteration(id,session_turn_state_id,position,status,created_at,code,llm_assistant_prose) VALUES(?1,?2,?3,'done',1,vis_pack_text(''),vis_pack_text('Artifact reply'))";
  await add(step,[iid,tid,1]);
  await add(step,[next,tid,2]);
  await add("UPDATE session_turn_soul SET user_request=vis_pack_text(?2) WHERE id=?1",[tid,`Test customer string ${token}`]);
  const [snapshotStatus, snapshotType, snapshotBytes] = await browser.evaluate(`call('/v1/sessions/${sid}/snapshot').then(async r=>
    [r.status,r.headers.get('content-type'),Array.from(new Uint8Array(await r.arrayBuffer()))])`);
  assert.equal(snapshotStatus,200,Buffer.from(snapshotBytes).toString());
  assert.equal(snapshotType,"application/octet-stream");
  const buffer = Buffer.from(snapshotBytes);
  assert.equal(buffer.subarray(0,8).toString(),"VISSNAP\0");
  assert.equal(buffer.readUInt32BE(8),3);
  const end = 16 + buffer.readUInt32BE(12);
  const manifest = JSON.parse(buffer.subarray(16,end));
  const payload = buffer.subarray(end);
  assert.equal(manifest.payload_sha256,createHash("sha256").update(payload).digest("hex"));
  assert.equal(manifest.root_session_id,sid);
  assert.deepEqual(manifest.counts,{attachments:0,council_entries:0,iterations:2,sessions:1,turns:1});
  function unpack(frame) {
    assert.equal(frame.subarray(0,5).toString(),"VISJ1");
    return JSON.parse(zstdDecompressSync(frame.subarray(5)));
  }
  const tree = unpack(payload).value.value.object;
  const request = tree.sessions[0].value.object.turns[0].value.object.soul.value.object.user_request;
  assert.equal(unpack(Buffer.from(request.value,"base64")).value,"Test customer string [REDACTED]");
  await add("UPDATE session_turn_soul SET user_request=vis_pack_text('Scoped artifact request') WHERE id=?1",[tid]);
  const inline = `INSERT INTO session_attachment(id,session_turn_soul_id,session_turn_iteration_id,position,
    kind,media_type,filename,audience,size_bytes,storage_codec,bytes,created_at)
    VALUES(?1,?2,?3,?4,'file','text/plain',?5,?6,?7,'zstd',unhex(?8),1)`;
  await add(inline,["hidden",tid,iid,0,"hidden.txt","model",content.length,packed]);
  await add(inline,["inline",tid,iid,1,"inline.txt","both",content.length,packed]);
  await add(`INSERT INTO session_attachment(id,session_turn_soul_id,session_turn_iteration_id,position,
    kind,media_type,filename,size_bytes,storage_uri,created_at)
    VALUES('reference',?1,?2,0,'file','text/plain','ref.txt',3,'vis-ref:///workspace/ref.txt',1)`,[tid,next]);
  const [galleryStatus, gallery] = await gateway(`/v1/sessions/${sid}/artifacts`);
  assert.equal(galleryStatus,200,JSON.stringify(gallery));
  assert.deepEqual(gallery.artifacts.map(row => [row.attachment_id,row.iteration_id,row.index,row.turn]),
    [["inline",iid,0,1],["reference",next,0,1]]);
  assert.equal(gallery.artifacts[1].storage,"reference");
  assert.equal(gallery.artifacts[1].path,"/workspace/ref.txt");
  const inlineUrl = `/v1/sessions/${sid}/iterations/${iid}/attachments/0`;
  assert.deepEqual(await browser.evaluate(`call(${JSON.stringify(inlineUrl)}).then(async r=>[r.status,await r.text()])`),[200,content]);
  assert.equal((await gateway(`${inlineUrl}/link`))[0],409);
  const ref = `/v1/sessions/${sid}/iterations/${next}/attachments/0`;
  for (const suffix of ["","/link"]) {
    assert.deepEqual(await gateway(ref+suffix), [409, {
      error:{type:"workspace-unavailable", message:"Session workspace is unavailable."},
    }]);
  }
  assert.equal((await gateway(inlineUrl.replace(sid, workspace)))[0],404);
  const [forkStatus, points] = await gateway(`/v1/sessions/${sid}/forks`);
  assert.equal(forkStatus,200,JSON.stringify(points));
  assert.deepEqual(points.turns.map(row => row.turn_id),[tid]);
  const trace = `/v1/sessions/${sid}/turns/${tid}/trace`;
  const [traceStatus, full] = await gateway(`${trace}?before=1&trace_revision=old`);
  assert.equal(traceStatus,200,JSON.stringify(full));
  assert.deepEqual(full.iterations.map(row => [row.id,row.attachments[0].attachment_id]),[[iid,"inline"],[next,"reference"]]);
  assert.equal(full.trace_revision,createHash("sha256").update(JSON.stringify([iid,next])).digest("hex"));
  assert.deepEqual(await gateway(`${trace}?before=1&trace_revision=${full.trace_revision}`),
    [200,{iterations:[full.iterations[0]],prefix_revision:full.trace_revision}]);
  assert.deepEqual(await gateway(trace.replace(sid, workspace)),[200,{iterations:[]}]);
  const [searchStatus, search] = await gateway("/v1/sessions/actions/search?q=artif");
  assert.equal(searchStatus,200,JSON.stringify(search));
  assert.equal(search.total,1);
  assert.equal(search.sessions[0].id,sid);
  const match = search.sessions[0].match;
  assert.equal(match.rank,1);
  assert.equal(match.request_snippet,"Scoped artifact request");
  assert.equal(match.reply_snippet,"Artifact reply");
  const [emptyStatus, empty] = await gateway("/v1/sessions/actions/search?q=%2B");
  assert.equal(emptyStatus,200,JSON.stringify(empty));
  assert.deepEqual(empty.sessions,[]);
  const fork = (session, input) => gateway(`/v1/sessions/${session}/forks`, "POST", input);
  await add("UPDATE session_turn_iteration SET user_input=vis_pack_doc(?2) WHERE id=?1",[iid,
    JSON.stringify({version:1,value:[{text:"A file",attachments:[{id:"inline"}]}]})]);
  const [noTurnsStatus, noTurns] = await fork(workspace, {});
  assert.equal(noTurnsStatus,409);
  assert.equal(noTurns.error.type,"no-turns");
  const [unknownStatus, unknown] = await fork(sid, {through_turn_id:next});
  assert.equal(unknownStatus,409);
  assert.equal(unknown.error.type,"unknown-turn");
  const tail = "00000000-0000-4000-8000-000000000038";
  await add("INSERT INTO session_turn_soul(id,session_state_id,position,created_at,user_request) VALUES(?1,?2,2,2,vis_pack_text('Source only'))", [tail,sid]);
  await add("INSERT INTO session_turn_state(id,session_turn_soul_id,version,status,created_at) VALUES(?1,?1,0,'running',2)", [tail]);
  const [createdStatus, created] = await fork(sid, {through_turn_id:tid});
  assert.equal(createdStatus,200,JSON.stringify(created));
  const copy = created.session.id;
  assert.notEqual(copy,sid);
  assert.equal(created.session.title,"Second title (fork)");
  assert.equal(created.session.turn_count,1);
  const [, copiedPoints] = await gateway(`/v1/sessions/${copy}/forks`);
  assert.equal(copiedPoints.turns[0].request,"Scoped artifact request");
  assert.notEqual(copiedPoints.turns[0].turn_id,tid);
  const [, copiedGallery] = await gateway(`/v1/sessions/${copy}/artifacts`);
  assert.deepEqual(copiedGallery.artifacts.map(row => row.filename),["inline.txt","ref.txt"]);
  const [cloned, copiedReference] = copiedGallery.artifacts;
  assert.ok(cloned.iteration_id < copiedReference.iteration_id);
  assert.notEqual(cloned.iteration_id,iid);
  assert.notEqual(cloned.attachment_id,"inline");
  const copiedInline = `/v1/sessions/${copy}/iterations/${cloned.iteration_id}/attachments/0`;
  assert.deepEqual(await browser.evaluate(`call(${JSON.stringify(copiedInline)}).then(async r=>[r.status,await r.text()])`),[200,content]);
  assert.equal((await gateway(inlineUrl.replace(sid,copy)))[0],404);
  const [, clonedTrace] = await gateway(`/v1/sessions/${copy}/turns/${copiedPoints.turns[0].turn_id}/trace`);
  assert.deepEqual(clonedTrace.iterations[0].user_input,[{text:"A file",attachments:[{id:cloned.attachment_id}]}]);
  const [wholeStatus, whole] = await fork(sid, {});
  assert.equal(wholeStatus,200,JSON.stringify(whole));
  assert.equal(whole.session.turn_count,2);
  const [, wholePoints] = await gateway(`/v1/sessions/${whole.session.id}/forks`);
  assert.equal(wholePoints.turns[1].request,"Source only");
  assert.equal(wholePoints.turns[1].status,"cancelled");
  assert.equal(wholePoints.turns[1].is_forked,true);
  const [, original] = await gateway(`/v1/sessions/${sid}/forks`);
  assert.deepEqual(original.turns.map(row => row.turn_id),[tid,tail]);
  const missingSnapshot = "00000000-0000-4000-8000-000000000039";
  assert.deepEqual(await gateway(`/v1/sessions/${missingSnapshot}/snapshot`),
    [404,{error:{type:"session-not-found",is_public:true,message:"unknown session",session_id:missingSnapshot}}]);
  assert.equal((await gateway(`/v1/sessions/${sid}/snapshot`))[0],409,
    "An external reference is not a self-contained snapshot attachment.");
  const aid = "00000000-0000-4000-8000-000000000039";
  const doc = value => JSON.stringify({version:1,value});
  const roots = [{path:"/workspace",guidance:{status:{"$vis":"keyword",value:[null,"missing"]}}}];
  const health = {breakdown:[{label:"User requests",tokens:18}],budget_tokens:100,"roots-digest":"roots-fixture"};
  await add("INSERT INTO request_roots(digest,roots) VALUES('roots-fixture',vis_pack_doc(?1))",[doc(roots)]);
  await add(`UPDATE session_turn_iteration SET input_tokens=16,request_health=vis_pack_doc(?2),cost_usd=0.01 WHERE id=?1`,[next,doc(health)]);
  const [usageStatus, {usage}] = await gateway(`/v1/sessions/${sid}/usage`);
  assert.equal(usageStatus,200,JSON.stringify(usage));
  assert.equal(usage.total_cost_usd,0.01);
  assert.equal(usage.health.last_request_tokens,16);
  assert.equal(usage.health.budget_remaining_tokens,84);
  assert.deepEqual(usage.health.breakdown,health.breakdown);
  assert.deepEqual(usage.health.roots,[{path:"/workspace",guidance:{status:"missing"}}]);
  assert.equal(usage.health["roots-digest"],undefined);
  assert.deepEqual(await gateway(`/v1/sessions/${workspace}/usage`),[200,{usage:null}]);
  await add(`INSERT INTO activity_history(id,session_soul_id,revision,metadata)
    VALUES(?1,?2,3,vis_pack_doc(?3))`,[aid,sid,doc({counts:{running:1,succeeded:1}})]);
  for (const [sequence,state,visible,summary] of [[1,"running",1,"First receipt"],
    [2,"succeeded",0,"Invisible receipt"],[3,"succeeded",1,"Final receipt"]]) {
    await add(`INSERT INTO activity_invocation(history_id,id,sequence,state,visible,payload)
      VALUES(?1,?2,?3,?4,?5,vis_pack_doc(?6))`,[aid,`opaque-${sequence}`,sequence,state,visible,
      doc({id:`opaque-${sequence}`,sequence,state,operation:"cat",presenter:"observation",summary,private:"private-note"})]);
  }
  const activity = `/v1/sessions/${sid}/activity/${aid}`;
  const [activityStatus, page] = await gateway(`${activity}?limit=1`);
  assert.equal(activityStatus,200,JSON.stringify(page));
  assert.deepEqual(page.history,{id:aid,revision:3,total:2,after:0,next_after:1});
  assert.equal(page.state,"running");
  assert.equal(page.rows[0].fallback.headline,"Reading");
  assert.equal(page.rows[0].private,undefined);
  const [, nextPage] = await gateway(`${activity}?after=1&revision=3`);
  assert.deepEqual(nextPage.rows.map(row => row.sequence),[3]);
  const [, found] = await gateway(`${activity}?q=FiNaL`);
  assert.deepEqual(found.rows.map(row => row.sequence),[3]);
  const [, noPrivate] = await gateway(`${activity}?q=private-note`);
  assert.deepEqual(noPrivate.rows,[]);
  assert.equal((await gateway(`${activity}?revision=2`))[0],409);
  assert.equal((await gateway(activity.replace(sid,workspace)))[0],404);
  assert.deepEqual(await browser.evaluate(`call(${JSON.stringify(`${activity}/export`)})
    .then(async r=>[r.status,r.headers.get("x-vis-activity-revision"),await r.text()])`),
    [200,"3","ACTIVITY\n\ncat [running]\n  First receipt\n\ncat [succeeded]\n  Final receipt"]);
  await add("UPDATE session_turn_iteration SET tool_calls=vis_pack_doc(?2) WHERE id=?1",[iid,
    doc([{activity:{history:{id:aid}}},{activity:{history:{id:workspace}}}])]);
  const [hydratedStatus, hydrated] = await gateway(trace);
  assert.equal(hydratedStatus,200,JSON.stringify(hydrated));
  assert.equal(hydrated.iterations[0].forms[0].activity.history.revision,3);
  assert.equal(hydrated.iterations[0].forms[1].activity,undefined);
  const [transcriptStatus, transcript] = await gateway(`/v1/sessions/${sid}/transcript?limit=1&offset=0`);
  assert.equal(transcriptStatus,200,JSON.stringify(transcript));
  assert.equal(transcript.turns[0].turn_id,tid);
  assert.equal(transcript.turns[0].iterations[0].forms[0].activity.history.revision,3);
  const [markdownStatus, markdownType, markdown] = await browser.evaluate(`call('/v1/sessions/${sid}/transcript.md').then(async r=>
    [r.status,r.headers.get('content-type'),await r.text()])`);
  assert.equal(markdownStatus,200,markdown);
  assert.equal(markdownType,"text/markdown; charset=utf-8");
  assert.match(markdown,/Scoped artifact request/);
  const [projectCode, looseProject] = await gateway("/v1/projects", "POST", {name:"Order check"});
  assert.equal(projectCode, 201, JSON.stringify(looseProject));
  const one = '00000000-0000-4000-8000-000000000057';
  const two = '00000000-0000-4000-8000-000000000058';
  const [, foreign] = await gateway("/v1/projects", "POST", {name:"Foreign project"});
  assert.ok(foreign.id, JSON.stringify(foreign));
  assert.ok((await storage("sql", `INSERT INTO session_soul(id,created_at,claimed_at) VALUES(?1,1,1),(?2,1,1)`, [one,two])).ok);
  assert.ok((await storage("sql", "UPDATE session_soul SET project_id=?2,project_position=0 WHERE id=?1", [sid,foreign.id])).ok);
  const ordering = `/v1/projects/${looseProject.id}/sessions`;
  assert.deepEqual(await gateway(ordering, "PATCH", {order:[one, sid, two, one]}),
    [200,{project_id:looseProject.id,count:2}]);
  assert.deepEqual(await gateway(ordering, "PATCH", {order:[two]}),
    [200,{project_id:looseProject.id,count:2}]);
  const moved = await storage("sql", "SELECT id,project_position FROM session_soul WHERE project_id=?1 ORDER BY project_position", [looseProject.id]);
  assert.deepEqual(moved.ok?.[0], [{id:two,project_position:0},{id:one,project_position:1}]);
  const [removeProject, removed] = await gateway(`/v1/projects/${looseProject.id}?is_recursive=true`, "DELETE");
  assert.equal(removeProject, 200, JSON.stringify(removed));
  assert.deepEqual(removed.deleted_session_ids,[two,one]);
  assert.equal((await gateway(`/v1/sessions/${sid}`))[0], 200);
  console.log(`${browser.version}: generation 27 to 28 OPFS upgrade, settings, automation restart, session fork, scoped artifacts, Activity, transcript and SSE replay`);
} finally {
  await browser?.close();
  server.close();
  await rm(home, { recursive: true, force: true, maxRetries: 5 });
}
