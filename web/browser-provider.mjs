// Test the WASM Fetch port with the loopback provider, not a live vendor.
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { createReadStream } from "node:fs";
import { mkdir, mkdtemp, rm, stat } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { createInterface } from "node:readline";
import { pipeline } from "node:stream/promises";
import { openBrowser } from "./chromium.mjs";
import { listen, serveDemo } from "./serve.mjs";

const files = new Map([
  ["/test/browser_provider.js", "text/javascript"],
  ["/test/browser_provider_bg.wasm", "application/wasm"],
]);
let providerBase, browser, peer;
const brokerCalls = [];
const server = createServer(async (req, res) => {
  try {
    if (files.has(req.url) && req.method === "GET") {
      const file = new URL(`../target/web${req.url}`, import.meta.url);
      res.writeHead(200, { "Content-Type": files.get(req.url), "Content-Length": (await stat(file)).size });
      await pipeline(createReadStream(file), res);
    } else if (req.url === "/broker/fixture" && req.method === "POST"
        && req.headers["x-vis-provider-path"] === "/v1/chat/completions") {
      brokerCalls.push(Boolean(req.headers.authorization));
      const chunks = [];
      for await (const chunk of req) chunks.push(chunk);
      const answer = await fetch(`${providerBase}/chat/completions`, { method: "POST",
        headers: { "content-type": "application/json" }, body: Buffer.concat(chunks) });
      res.writeHead(answer.status, { "Content-Type": answer.headers.get("content-type") });
      for await (const chunk of answer.body) res.write(chunk);
      res.end();
    } else await serveDemo(req, res);
  } catch { res.destroy(); }
});
const home = await mkdtemp(join(tmpdir(), "vis-browser-provider-"));
try {
  const origin = `http://127.0.0.1:${await listen(server, 0)}`;
  const peerHome = join(home, "peer-home");
  await Promise.all([mkdir(join(home, "workspace")), mkdir(peerHome)]);
  peer = spawn("bin/golden", ["provider", home], { stdio: ["ignore", "pipe", "inherit"],
    env: { ...process.env, HOME: peerHome, VIS_HOME: join(peerHome, "vis"), VIS_GOLDEN_CORS_ORIGIN: origin } });
  const lines = createInterface({ input: peer.stdout });
  [providerBase] = await Promise.race([once(lines, "line"), once(peer, "close").then(() => {
    throw new Error("The scripted provider did not start.");
  })]);
  lines.close();
  assert.match(providerBase, /^http:\/\/127\.0\.0\.1:[0-9]+\/v1$/);
  browser = await openBrowser(home, `${origin}/`);
  const setup = `
    const {fetchLease} = await import('/provider-fetch.js');
    const {default: init, verify_style, verify_turn} = await import('/test/browser_provider.js');
    await init();
    const base = ${JSON.stringify(providerBase)};
    const origin = new URL(base).origin;
    const direct = fetchLease({origins:[origin]});
  `;
  const actual = await browser.evaluate(`(async () => { ${setup}
    const styles = ['chat', 'responses', 'messages', 'gemini', 'cloud-code'];
    return await Promise.all(styles.map(style => verify_style(direct, base, style)));
  })()`);
  assert.deepEqual(actual, ["Hello from the scripted provider.", "ok", "", "Run.", "Cloud reply."]);
  const result = await browser.evaluate(`(async () => { ${setup}
    const broker = fetchLease({broker:'/broker/fixture', upstream:origin, paths:['/v1/chat/completions']});
    let rejected = false;
    try { broker('POST', origin + '//outside', [], new Uint8Array()); } catch { rejected = true; }
    if (!rejected) throw new Error('An unlisted broker target was accepted.');
    return [JSON.parse(await verify_turn(direct, base)), await verify_style(broker, base, 'chat')];
  })()`);
  assert.match(JSON.stringify(result[0]), /The result is 42\./);
  assert.equal(result[1], "Hello from the scripted provider.");
  assert.deepEqual(brokerCalls, [false], "Vendor authorization must not go to the broker.");
  console.log(`${browser.version}: five provider styles over Fetch/CORS, fixed broker, and run_turn with a stand-in tool`);
} finally {
  await browser?.close();
  if (peer && peer.exitCode === null && peer.signalCode === null) {
    const exit = once(peer, "close");
    peer.kill();
    await exit;
  }
  server.close();
  await rm(home, { recursive: true, force: true, maxRetries: 5 });
}
