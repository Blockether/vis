// Replace a production worker while an admitted turn is running.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { until, withHost } from "./holding-fixture.mjs";

const full = process.argv.includes("--full");
const root = new URL(full ? "../target/web-full/" : "../target/web/", import.meta.url);
const entry = await readFile(new URL("turn-worker.js", root), "utf8");
const router = await readFile(new URL("router.js", root), "utf8");
const storageEntry = await readFile(new URL("storage-worker.js", root), "utf8");
async function releases(group, file) {
  const original = await readFile(new URL(`${group}/${file}`, root));
  // Add a custom section. Both builds execute the same logic with different bytes.
  const changed = [0x61, 0x62].map(suffix => Buffer.concat([original, Buffer.from([0, 2, 1, suffix])]));
  return [original, ...changed].map(bytes => {
    const sha = createHash("sha256").update(bytes).digest();
    return {bytes, url: `${file}?v=${sha.toString("hex")}`, integrity: `sha256-${sha.toString("base64")}`};
  });
}
const modules = await releases("turns", "vis_wasm_bg.wasm");
const stores = await releases("pkg", "browser_storage_bg.wasm");
const pin = ({url, integrity}) => JSON.stringify({url, integrity});
let version = 0, stale = false;
const received = [], storageReceived = [];
await withHost(async ({ browser, address, token, calls, waiting, start, gateway, session, turn, end }) => {
  assert.equal(await start(), null);
  assert.deepEqual(received, [modules[0].url]);
  assert.deepEqual(storageReceived, [stores[0].url]);
  const sid = await session("Before the update");
  await browser.evaluate("window.oldController = navigator.serviceWorker.controller");
  const prompt = "Hold through worker update";
  const tid = await turn(sid, prompt);
  await until(() => calls.get(prompt) === 1, "No provider request before update.");
  version = 1;
  stale = true;
  // Start without awaiting so the fixture can finish the old turn after install.
  await browser.evaluate(`window.update = (async () => {
    const { start } = await import('/page.js');
    const profile = { id: 'fixture', endpoint: location.origin + '/fixture/v1', model: 'fixture', style: 'chat', resumeScope: 'hosting-fixture' };
    return start(${JSON.stringify(token)}, true, profile, undefined, {update: true}).then(() => null, error => error.code ?? error.message);
  })(); void 0`);
  await until(async () => (await gateway("/healthz"))[0] === 503, "The old worker did not enter handoff.");
  assert.equal(await browser.evaluate("navigator.serviceWorker.controller === window.oldController"), true);
  assert.deepEqual(received, [modules[0].url]);
  assert.deepEqual(storageReceived, [stores[0].url]);
  waiting.get(prompt)();
  assert.equal(await browser.evaluate("window.update"), "gateway-unavailable", "A stale Wasm reply must not start a new gateway.");
  assert.equal(await browser.evaluate("navigator.serviceWorker.controller !== window.oldController"), true);
  assert.deepEqual(received, modules.slice(0, 2).map(row => row.url));
  assert.deepEqual(storageReceived, stores.slice(0, 2).map(row => row.url));
  stale = false;
  assert.equal(await start(), null);
  const resume = await end(sid, tid, "completed");
  assert.ok(JSON.stringify(resume).includes(prompt));
  assert.equal((await gateway(`/v1/sessions/${sid}`))[1].title, "Before the update");
  assert.equal(calls.get(prompt), 1);
  // A second document keeps the old Worker active while its owner reloads.
  const keeper = await browser.tab(address);
  try {
    const parkPrompt = "Hold for reload with a waiting worker";
    const parked = await turn(sid, parkPrompt);
    await until(() => calls.get(parkPrompt) === 1, "No provider request before the planned reload.");
    version = 2;
    await browser.evaluate("navigator.serviceWorker.getRegistration().then(r => r.update()).then(() => undefined)");
    await until(() => browser.evaluate("navigator.serviceWorker.getRegistration().then(r => Boolean(r.waiting))"),
      "The next worker did not wait for the owner.");
    await browser.evaluate(`import('/page.js').then(m => m.prepareReload(${JSON.stringify(token)}, {timeout_ms: 0, grace_ms: 3000}))`);
    await browser.evaluate("window.oldPage = true");
    await browser.call("Page.reload");
    await until(() => browser.evaluate("!window.oldPage && document.readyState === 'complete'").catch(() => false),
      "The owner did not reload.");
    assert.equal(await start(), null);
    assert.deepEqual(received, [modules[0].url, modules[1].url, modules[1].url, modules[2].url]);
    assert.deepEqual(storageReceived, [stores[0].url, stores[1].url, stores[2].url]);
    await end(sid, parked, "completed");
    assert.equal(calls.get(parkPrompt), 2);
  } finally { await keeper.close(); }
  console.log(`${browser.version}: ${full ? "vis" : "vis-micro"}: 4 update cases passed (finish old turn, reject stale Wasm, restore session, park with another tab open)`);
}, { full, assets(req, res) {
  if (req.url === "/router.js") {
    res.writeHead(200, {"content-type":"text/javascript", "cache-control":"no-store"});
    res.end(`${router}\n// Router fixture build ${version}\n`);
    return true;
  }
  if (req.url === "/turn-worker.js") {
    res.writeHead(200, {"content-type":"text/javascript", "cache-control":"no-store"});
    assert.ok(entry.includes(pin(modules[0])));
    res.end(entry.replace(pin(modules[0]), pin(modules[version])));
    return true;
  }
  if (req.url === "/storage-worker.js") {
    res.writeHead(200, {"content-type":"text/javascript", "cache-control":"no-store"});
    assert.ok(storageEntry.includes(pin(stores[0])));
    res.end(storageEntry.replace(pin(stores[0]), pin(stores[version])));
    return true;
  }
  if (req.url?.startsWith("/pkg/browser_storage_bg.wasm")) {
    const url = req.url.slice("/pkg/".length);
    const asset = stores.find(row => row.url === url);
    storageReceived.push(url);
    if (!asset) res.writeHead(404).end();
    else res.writeHead(200, {"content-type":"application/wasm", "cache-control":"public, max-age=31536000, immutable"})
      .end(asset.bytes);
    return true;
  }
  if (req.url?.startsWith("/turns/vis_wasm_bg.wasm")) {
    const url = req.url.slice("/turns/".length);
    const asset = modules.find(row => row.url === url);
    received.push(url);
    if (!asset) res.writeHead(404).end();
    else res.writeHead(200, {"content-type":"application/wasm", "cache-control":stale ? "no-store" : "public, max-age=31536000, immutable"})
      .end(stale ? modules[0].bytes : asset.bytes);
    return true;
  }
  return false;
} });
