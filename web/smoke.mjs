import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { gzipSync } from "node:zlib";
import { openBoot, BrowserConfig, body_limit } from "../target/web/boot.js";
import { boot } from "../target/web/pkg/boot-assets.js";
import { answer, streamBody } from "../target/web/transport.js";

let routeLoads = 0;
const createGateway = await openBoot({
  primary: await readFile(new URL(`../target/web/pkg/${boot}`, import.meta.url)),
  secondary: async (url, imports) => {
    routeLoads++;
    return WebAssembly.instantiate(await readFile(url), imports);
  },
});
const token = "browser-smoke-test";
const config = new BrowserConfig(token, "127.0.0.1", 8096);
const asset = new URL("../target/web/openapi.json.gz", import.meta.url);
let loads = 0;
let bad = false;
config.set_openapi_loader(async (_etag, size) => {
  loads++;
  return bad ? new Uint8Array(size) : await readFile(asset);
});
const gateway = createGateway(config);
const headers = { authorization: `Bearer ${token}`, "content-type": "application/json", "x-vis-protocol": "24" };
const encoding = new TextEncoder();
const decoder = new TextDecoder();
const origin = "http://127.0.0.1:8096";
const { waitForTurn } = await import("./chat.js");
const gap = encoderFrame({ type: "event.elided", event_type: "replay", seq: 100 });
let canonicalReads = 0;
const reply = await waitForTurn(new Blob([gap]).stream(), "missed", async () => {
  canonicalReads++;
  return "completed";
});
assert.equal(reply, "turn.completed");
assert.equal(canonicalReads, 1);
function encoderFrame(value) { return encoding.encode(`data: ${JSON.stringify(value)}\n\n`); }
const send = (target, options) => answer(gateway, new Request(`${origin}${target}`, options), body_limit(), () => {});

// The worker module keeps the same VISJ1 and schema APIs off the boot path.
const storage = await import("../target/web/pkg/browser_storage.js");
await storage.default({ module_or_path: await readFile(new URL("../target/web/pkg/browser_storage_bg.wasm", import.meta.url)) });
assert.equal(JSON.parse(storage.sqlite_schema()).generation, 28);
assert.equal(JSON.parse(storage.sqlite_schema()).upgrade_from, 27);
const document = encoding.encode('{"value":"Żółć","version":1}');
// A content-sized Zstandard frame with one raw block.
const visj1 = Uint8Array.of(...encoding.encode("VISJ1"), 0x28, 0xb5, 0x2f, 0xfd,
  0x20, document.length, (document.length << 3) | 1, (document.length << 3) >> 8, 0, ...document);
assert.equal(storage.sqlite_vis_text(visj1), "Żółć");
assert.throws(() => storage.sqlite_vis_text(visj1.subarray(0, -1)));

const health = await send("/healthz");
assert.equal(health.status, 200);
assert.equal((await health.json()).require_token, true);
assert.equal((await send("/readyz", { headers })).status, 200);
assert.equal((await send("/v1/settings", { method: "OPTIONS" })).status, 204);
await gateway.automation_tick();
assert.equal(routeLoads, 0, "Boot requests and the timer do not load the route module.");
const attach = await send("/v1/attach?fleet=true", { headers });
assert.equal(attach.status, 200);
assert.equal(attach.headers.get("content-type"), "text/event-stream");
assert.equal(routeLoads, 1, "Attach loads the route module.");
const attachReader = attach.body.getReader();
const hello = decoder.decode((await attachReader.read()).value);
const helloData = JSON.parse(hello.split("\n").find(line => line.startsWith("data: ")).slice(6));
assert.equal(helloData.type, "stream.ready");
assert.match(helloData.stream_id, /^[A-Za-z0-9_-]{22}$/);
const control = () => send(`/v1/attach/${helloData.stream_id}`, { method: "POST", headers, body: "{}" });
assert.deepEqual(await (await control()).json(), { attached: [], detached: [], missing: [] });
await attachReader.cancel();
assert.equal((await control()).status, 404);
assert.equal((await send("/v1/settings", { headers })).status, 200);
assert.equal(routeLoads, 1, "Settings reuse the route module.");

let reads = 0;
const read = () => { reads++; return Promise.resolve(encoding.encode('{"kind":"tui-client"}')); };
const refused = await gateway.handle("POST", "/v1/clients", ["x-vis-protocol", "24"], read);
assert.equal(refused.status, 401);
refused.free();
assert.equal(reads, 0, "auth must run before reading the body");
const tooLarge = await gateway.handle("POST", "/v1/clients", Object.entries(headers).flat(), () => undefined);
assert.equal(tooLarge.status, 413);
tooLarge.free();
const first = await gateway.handle("POST", "/v1/clients", Object.entries(headers).flat(), read);
assert.equal(reads, 1);
assert.equal(first.status, 200);
const lease = JSON.parse(decoder.decode(first.take_bytes())).client_id;
first.free();
assert.match(lease, /^[0-9a-f]{8}-[0-9a-f]{4}-4[a-f0-9]{3}-[89ab][a-f0-9]{3}-[a-f0-9]{12}$/);
const second = await send("/v1/clients", {
  method: "POST", headers: { ...headers, "content-encoding": "gzip" },
  body: gzipSync('{"kind":"python-sdk","name":"browser-smoke"}'),
});
assert.equal(second.status, 200);
const registered = await second.json();
assert.notEqual(registered.client_id, lease);
assert.equal(registered.status.client_leases, 2);
assert.equal((await (await send(`/v1/clients/${lease}`, { method: "DELETE", headers })).json()).status.client_leases, 1);

const setting = "/v1/settings/agent_name";
const before = await send(setting, { headers });
assert.equal(before.status, 200);
const baseline = await before.json();
assert.equal(baseline.setting?.value ?? baseline.value, "Vis");
const update = await send("/v1/settings", {
  method: "POST", headers, body: JSON.stringify({ id: "agent_name", action: "value", value: "Browser Vis" }),
});
assert.equal(update.status, 200);
const saved = await (await send(setting, { headers })).json();
assert.equal(saved.setting?.value ?? saved.value, "Browser Vis");

const mcpPath = "/v1/mcp/servers";
const emptyMcp = await send(mcpPath, { headers });
assert.equal(emptyMcp.status, 200);
assert.deepEqual(await emptyMcp.json(), { servers: [] });
const mcpSaved = await send(mcpPath, {
  method: "POST", headers, body: JSON.stringify({
    name: "Fixture MCP", server: { transport: "streamable_http", url: "https://example.invalid/mcp",
      headers: { Authorization: "fixture-only" } },
  }),
});
assert.equal(mcpSaved.status, 200);
const mcpRow = await mcpSaved.json();
assert.equal(mcpRow.name, "fixture-mcp");
assert.deepEqual(mcpRow.header_names, ["Authorization"]);
assert.ok(!JSON.stringify(mcpRow).includes("fixture-only"));
assert.equal((await send(`${mcpPath}/fixture-mcp`, { method: "DELETE", headers })).status, 200);
const callsPath = "/v1/sessions/00000000-0000-4000-8000-000000000033/client-calls";
assert.equal((await send(callsPath, { headers })).status, 403);
const missingCall = await send(callsPath, {
  headers: { ...headers, "x-vis-client-id": registered.client_id },
});
// This browser has no session store. A live lease reaches that boundary.
assert.equal(missingCall.status, 503);
assert.equal((await missingCall.json()).error.type, "store-unavailable");

assert.equal(loads, 0);
const openapi = await send("/openapi.json", { headers: { "accept-encoding": "gzip" } });
assert.equal(openapi.status, 200);
assert.equal(openapi.headers.get("content-encoding"), null);
assert.equal((await openapi.json()).openapi, "3.1.1");
const cached = await send("/openapi.json", { headers: { "if-none-match": openapi.headers.get("etag") } });
assert.equal(cached.status, 304);
assert.equal(cached.body, null);
assert.equal(loads, 1, "A 304 does not load the asset.");
bad = true;
assert.equal((await send("/openapi.json")).status, 503);
assert.equal(loads, 2);
const head = await send("/healthz", { method: "HEAD" });
assert.equal(head.body, null);
const redirect = await send("/v1/admin/status/?raw=a%2Bb%20c&repeat=1&repeat=2", { headers });
assert.equal(redirect.status, 301);
assert.equal(redirect.headers.get("location"), "/v1/admin/status?raw=a%2Bb%20c&repeat=1&repeat=2");

// Check the JS stream adapter with a scripted source; no event hub is linked here.
const frames = [": ping\n\n", "id: 1\ndata: {}\n\n"].map(frame => encoding.encode(frame));
let pulls = 0;
let dropped = 0;
let ended = 0;
let wake;
const source = {
  next_chunk() { return Promise.resolve(frames[pulls++]); },
  free() { dropped++; },
};
let abort = new AbortController();
let reader = streamBody(source, abort.signal, () => ended++).getReader();
assert.equal(pulls, 0);
assert.deepEqual((await reader.read()).value, frames[0]);
assert.deepEqual((await reader.read()).value, frames[1]);
assert.equal((await reader.read()).done, true);
assert.deepEqual([pulls, dropped, ended], [3, 1, 1]);
for (const mode of ["abort", "cancel"]) {
  let entered;
  const running = new Promise(resolve => { entered = resolve; });
  abort = new AbortController();
  reader = streamBody({
    next_chunk() { entered(); return new Promise(resolve => { wake = resolve; }); },
    free() { dropped++; wake(); },
  }, abort.signal, () => ended++).getReader();
  const pending = reader.read();
  await running;
  if (mode === "abort") {
    abort.abort();
    await assert.rejects(pending, { name: "AbortError" });
  } else {
    await reader.cancel();
    assert.equal((await pending).done, true);
  }
}
assert.deepEqual([dropped, ended], [3, 3]);
gateway.free();
console.log("browser boundary: auth, lazy/gzip/limited bodies, leases, settings, MCP, extension admission, ETag, redirect and stream adapter pass");
