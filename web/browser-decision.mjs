// Test the production decision registry and ZIP import in a private origin.
import assert from "node:assert/strict";
import { createHash, randomUUID } from "node:crypto";
import { createReadStream } from "node:fs";
import { mkdtemp, readFile, rm, stat } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { pipeline } from "node:stream/promises";
import { setTimeout as sleep } from "node:timers/promises";
import pin from "../target/web-full/inference/gliner-pin.js";
import { openBrowser } from "./chromium.mjs";
import { listen, serveFull } from "./serve.mjs";

const archive = process.env.VIS_TEST_DECISION_ARCHIVE;
assert.ok(archive, "Set VIS_TEST_DECISION_ARCHIVE to the pinned GLiNER ZIP.");
assert.equal((await stat(archive)).size, pin.bytes);
const hash = createHash("sha256");
for await (const chunk of createReadStream(archive)) hash.update(chunk);
assert.equal(hash.digest("hex"), pin.sha256);

const token = randomUUID();
const reference = `sha256-${pin.sha256}`;
const root = "/v1/decisions/models";
const alias = "/v1/decisions/aliases/golden";
const fixture = "/__decision-fixture";
const server = createServer((request, response) => {
  if (request.url === fixture) {
    response.writeHead(200, { "Content-Type": "application/zip", "Content-Length": pin.bytes });
    void pipeline(createReadStream(archive), response).catch(() => response.destroy());
  } else void serveFull(request, response);
});
const home = await mkdtemp(join(tmpdir(), "vis-browser-decision-"));
let browser;

async function boot(port) {
  browser = await openBrowser(home, `http://127.0.0.1:${port}/`);
  await browser.evaluate(`(async () => {
    await import('/page.js').then(m => m.start(${JSON.stringify(token)}, true));
    globalThis.send = async (target, method = 'GET', body, authorized = true) => {
      const zip = body instanceof Blob;
      const headers = { 'x-vis-protocol': '24' };
      if (authorized) headers.authorization = ${JSON.stringify(`Bearer ${token}`)};
      if (body !== undefined) headers['content-type'] = zip ? 'application/zip' : 'application/json';
      if (zip) headers['x-content-sha256'] = ${JSON.stringify(pin.sha256)};
      const reply = await fetch(target, { method, headers, cache: 'no-store',
        body: body === undefined || zip ? body : JSON.stringify(body), signal: AbortSignal.timeout(120000) });
      return { status: reply.status, body: await reply.json() };
    };
  })()`);
}

const call = (...args) => browser.evaluate(`send(...${JSON.stringify(args)})`);
async function readLater(work) {
  await browser.evaluate(`(() => {
    delete globalThis.decisionResult;
    void (${work}).then(result => globalThis.decisionResult = { result }, error => globalThis.decisionResult = { error: String(error) });
  })()`);
  for (let i = 0; i < 250; i++) {
    const state = await browser.evaluate("globalThis.decisionResult");
    if (state) {
      assert.ok(!state.error, state.error);
      return state.result;
    }
    await sleep(500);
  }
  throw new Error("The decision request did not finish in 125 seconds.");
}

try {
  const port = await listen(server, 0);
  await boot(port);
  assert.equal((await call(alias)).status, 404);
  const bad = await browser.evaluate(`send(${JSON.stringify(root)}, 'POST', new Blob(['not the archive']))`);
  assert.equal(bad.status, 400, JSON.stringify(bad));
  assert.equal(bad.body.error.reason, "archive-checksum", JSON.stringify(bad));
  const tooLarge = await readLater(`(async () => {
    const response = await fetch(${JSON.stringify(fixture)});
    const blob = await response.blob();
    if (blob.size !== ${pin.bytes}) throw new Error("bad fixture bytes: " + response.status + " " + blob.size);
    return send(${JSON.stringify(root)}, 'POST', new Blob([blob, 'x']));
  })()`);
  assert.equal(tooLarge.status, 413, JSON.stringify(tooLarge));
  assert.equal(tooLarge.body.error.type, "upload-too-large");
  assert.equal((await call(`${root}/${reference}`)).status, 404);
  const start = Date.now();
  const upload = await readLater(`fetch(${JSON.stringify(fixture)}).then(r => r.blob()).then(blob =>
    send(${JSON.stringify(root)},'POST',blob))`);
  assert.deepEqual(upload, { status: 201, body: { installed: true, model_ref: reference, revision: pin.revision } });
  const elapsed = Date.now() - start;
  assert.deepEqual(await call(alias, "PUT", { model_ref: reference }), { status: 200, body: { alias: "golden", model_ref: reference } });
  const conflict = await call(alias, "PUT", { model_ref: reference });
  assert.equal(conflict.status, 409);
  assert.equal(conflict.body.error.reason, "alias-conflict");

  const query = { model: "golden", state: "The bus arrives in five minutes.", questions: {
    transport: { type: "choice", instructions: "Which vehicle arrives?", criteria: { bus: "Bus", train: "Train" } },
  } };
  // Read the same alias after a browser restart. The graph starts cold.
  if (process.env.VIS_BROWSER === "firefox") {
    await browser.evaluate("navigator.serviceWorker.getRegistration().then(r => r?.unregister())");
  }
  await browser.close();
  browser = undefined;
  await boot(port);
  assert.equal((await call(alias)).body.model_ref, reference);
  assert.equal((await call(`${root}/${reference}`)).body.residency, "cold");
  const decision = await call("/v1/systemone", "POST", query);
  assert.equal(decision.status, 200, JSON.stringify(decision));
  assert.deepEqual(decision.body.routing, { model: "golden", model_ref: reference, revision: pin.revision });
  assert.ok(Number.isFinite(decision.body.answers.transport.action.act_probability));
  assert.ok(decision.body.usage.input_tokens > 0);
  assert.deepEqual(await call("/v1/systemone", "POST", query), decision);
  assert.equal((await call(`${root}/${reference}`)).body.residency, "ready");
  console.log(`${browser.version}: verified ${pin.bytes} upload bytes in ${elapsed} ms, alias CAS and cold restart, typed ORT inference`);
} finally {
  await browser?.close();
  await new Promise(resolve => server.close(resolve));
  await rm(home, { recursive: true, force: true, maxRetries: 5 });
}
