// Smoke test an extracted web archive on a static origin.
import assert from "node:assert/strict";
import { createHash, randomUUID } from "node:crypto";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { createConnection } from "node:net";
import { tmpdir } from "node:os";
import { join, resolve, sep } from "node:path";
import { pathToFileURL } from "node:url";
import { openBrowser } from "./chromium.mjs";
import { demoServer, listen } from "./serve.mjs";
import { hostingPolicy } from "./hosting-policy.mjs";

assert.equal(process.argv.length, 3, "Use: node web/browser-release.mjs <extracted-web-archive>");
const base = pathToFileURL(resolve(process.argv[2]) + sep);
const file = name => readFile(new URL(name, base));
const { edition } = JSON.parse(await file("manifest.json"));
assert.ok(["vis", "vis-micro"].includes(edition));
const full = edition === "vis";
assert.match((await file("vis-docs/SOURCE")).toString().trim(), /^[0-9a-f]{40}$/);
const home = await mkdtemp(join(tmpdir(), "vis-static-host-"));
const server = demoServer(full, base);
const paths = [];
server.prependListener("request", (req, res) => {
  paths.push(req.url);
  res.setHeader("Content-Security-Policy", hostingPolicy);
  res.setHeader("Cross-Origin-Opener-Policy", "same-origin");
  res.setHeader("Cross-Origin-Embedder-Policy", "require-corp");
});
let browser;

try {
  const port = await listen(server, 0);
  browser = await openBrowser(home, `http://127.0.0.1:${port}/`);
  assert.equal(await browser.evaluate("crossOriginIsolated"), true);
  assert.equal(await browser.evaluate("fetch('/healthz').then(r => r.status)"), 404);
  const token = randomUUID();
  await browser.evaluate(`(async () => {
    await import('/page.js').then(m => m.start(${JSON.stringify(token)}, true));
    const headers = {authorization: ${JSON.stringify(`Bearer ${token}`)}, 'x-vis-protocol': '23'};
    globalThis.read = (path, accept) => fetch(path, { headers: {...headers, ...(accept ? {accept} : {})}, cache: 'no-store' });
    globalThis.receipt = async path => {
      const response = await read(path);
      const bytes = await response.arrayBuffer();
      const sum = await crypto.subtle.digest('SHA-256', bytes);
      return [response.status, response.headers.get('content-type'),
        [...new Uint8Array(sum)].map(x => x.toString(16).padStart(2, '0')).join('')];
    };
  })()`);
  assert.equal(await browser.evaluate("read('/healthz').then(r => r.status)"), 200);
  assert.ok(!paths.some(path => path.startsWith("/vis-docs/") || path.startsWith("/inference/ort/")
    || path === "/inference-worker.js"));
  for (const [route, name, mime] of [
    ["/docs", "index.html", "text/html; charset=utf-8"],
    ["/docs/quickstart", "quickstart.html", "text/html; charset=utf-8"],
    ["/docs/assets/search.json", "assets/search.json", "application/json; charset=utf-8"],
  ]) {
    const hash = createHash("sha256").update(await file(`vis-docs/${name}`)).digest("hex");
    assert.deepEqual(await browser.evaluate(`receipt(${JSON.stringify(route)})`), [200, mime, hash]);
    assert.ok(paths.includes(`/vis-docs/${name}`));
  }
  assert.equal(await browser.evaluate("read('/docs/quickstart.md').then(r => new URL(r.url).pathname)"), "/docs/quickstart");
  assert.deepEqual(await browser.evaluate(`read('/docs/missing-golden-page').then(async r => [r.status, await r.json()])`),
    [404, { error: { message: "no such doc", type: "not-found" } }]);
  assert.equal(await browser.evaluate(`read('/openapi.json').then(r => r.json()).then(j => typeof j.openapi)`), "string");
  const metrics = await browser.evaluate(`read('/metrics', 'application/json').then(async r => [r.status, await r.json()])`);
  assert.equal(metrics[0], 200);
  assert.equal(metrics[1].turns_total, 0);
  assert.equal(metrics[1].tokens_input, 0);
  assert.equal(metrics[1].gateway_client_leases, 0);
  assert.deepEqual(metrics[1].per_session, {});
  assert.match(await browser.evaluate(`read('/metrics').then(r => r.text())`), /^vis_turn_tokens_total\{kind="input"\} 0$/m);
  if (full) {
    const result = await new Promise((ok, fail) => {
      const socket = createConnection({ port, host: "127.0.0.1" });
      socket.setTimeout(3000, () => socket.destroy(new Error("No upgrade refusal.")));
      socket.on("error", fail);
      socket.on("connect", () => socket.write("GET /v1/sessions/test/voice/live/test/media HTTP/1.1\r\n"
        + `Host: 127.0.0.1:${port}\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n\r\n`));
      let text = "";
      socket.setEncoding("utf8").on("data", chunk => { text += chunk; });
      socket.on("end", () => ok(text));
    });
    assert.match(result, /^HTTP\/1\.1 501 /);
    assert.equal(JSON.parse(result.split("\r\n\r\n")[1]).error.type, "voice-media-unavailable");
  }
  console.log(`${browser.version}: ${edition} starts from static files; pinned manual, search, metrics and host rules pass`);
} finally {
  await browser?.close();
  if (server.listening) await new Promise(done => server.close(done));
  await rm(home, { recursive: true, force: true, maxRetries: 5 });
}
