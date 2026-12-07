// Test session creation with verified model bytes. This does not run inference.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { createReadStream } from "node:fs";
import { mkdtemp, readFile, rm, stat } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { pipeline } from "node:stream/promises";
import { setTimeout as sleep } from "node:timers/promises";
import { openBrowser } from "./chromium.mjs";
import { listen, serveFull } from "./serve.mjs";

const [root, model, provider = "wasm", requested] = process.argv.slice(2);
assert.ok(root && model && ["wasm", "webgpu"].includes(provider),
  "Use: node web/browser-graph-probe.mjs CACHE MODEL [wasm|webgpu] [GRAPH]");
const catalog = JSON.parse(await readFile(new URL("../crates/inference/vis-inference-catalog/speech-manifest.json", import.meta.url)));
const spec = catalog.find(row => row.id === model)?.sources.find(row => row.kind === "files");
assert.ok(spec, "Select a pinned model with individual graph pins.");
const graphs = spec.files.filter(row => row.path.endsWith(".onnx") && (!requested || row.path === requested));
assert.ok(graphs.length, "This model has no individual graph pins.");
for (const { bytes, sha256, path } of graphs) {
  const file = join(root, sha256);
  assert.equal((await stat(file)).size, bytes, path);
  const digest = createHash("sha256");
  for await (const chunk of createReadStream(file)) digest.update(chunk);
  assert.equal(digest.digest("hex"), sha256, path);
}

const source = await readFile(new URL("browser-graph-worker.mjs", import.meta.url));
const server = createServer((request, response) => {
  const path = request.url;
  if (request.method === "GET" && path === "/graph-worker.mjs") {
    response.writeHead(200, { "Content-Type": "text/javascript" }).end(source);
    return;
  }
  const graph = graphs.find(item => path === `/graph/${item.sha256}`);
  if (request.method === "GET" && graph) {
    response.writeHead(200, { "Content-Type": "application/octet-stream", "Content-Length": graph.bytes });
    void pipeline(createReadStream(join(root, graph.sha256)), response).catch(() => response.destroy());
    return;
  }
  void serveFull(request, response);
});
const home = await mkdtemp(join(tmpdir(), "vis-graph-probe-"));
let browser;
try {
  const port = await listen(server, 0);
  browser = await openBrowser(home, `http://127.0.0.1:${port}/`);
  await browser.evaluate(`(() => {
    const worker = new Worker("/graph-worker.mjs", { type: "module" });
    const updates = globalThis.graphProbe = { progress: [] };
    function finish(result) { updates.result = result; worker.terminate(); }
    worker.onmessage = ({ data }) => data.progress ? updates.progress.push(data.progress) : finish(data);
    worker.onerror = event => finish({ error: event.message || "The graph Worker stopped." });
    worker.postMessage(${JSON.stringify({ graphs: graphs.map(({ path, bytes, sha256 }) => ({ path, bytes, sha256 })), provider })});
  })()`);
  let result, reported = 0;
  for (let i = 0; i < 300 && !result; i++) {
    const state = await browser.evaluate("globalThis.graphProbe");
    for (const progress of state.progress.slice(reported)) console.error(JSON.stringify(progress));
    reported = state.progress.length;
    result = state.result;
    if (!result) await sleep(1000);
  }
  assert.ok(result, "The graph Worker did not finish in five minutes.");
  console.log(JSON.stringify({ browser: browser.version, model, provider, ...result }));
  if (result.error) process.exitCode = 1;
} finally {
  await browser?.close();
  await new Promise(resolve => server.close(resolve));
  await rm(home, { recursive: true, force: true });
}
