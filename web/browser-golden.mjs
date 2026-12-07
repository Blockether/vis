// Run against an installed Chromium. This file is not part of the demo package.
import assert from "node:assert/strict";
import { randomBytes } from "node:crypto";
import { spawn } from "node:child_process";
import { createReadStream } from "node:fs";
import { once } from "node:events";
import { mkdir, mkdtemp, readFile, rm, stat, writeFile } from "node:fs/promises";
import { pipeline } from "node:stream/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join, resolve, sep } from "node:path";
import { pathToFileURL } from "node:url";
import { createInterface } from "node:readline";
import { nativeFixture } from "./native-fixture.mjs";
import { addRuntimeFixture } from "./runtime-fixture.mjs";
import { openBrowser } from "./chromium.mjs";
import { listen, serveDemo, serveFull } from "./serve.mjs";

const args = process.argv.slice(2);
const full = args.includes("--full");
const base = process.env.VIS_WEB_PACKAGE_OUT
  ? pathToFileURL(resolve(process.env.VIS_WEB_PACKAGE_OUT) + sep)
  : new URL(full ? "../target/web-full/" : "../target/web/", import.meta.url);
const { openBoot, BrowserConfig } = await import(new URL("boot.js", base));
const { boot } = await import(new URL("pkg/boot-assets.js", base));
const serve = full ? serveFull : serveDemo;

const token = "browser-golden-fixture-token";
const decoder = new TextDecoder();
const goldenHeader = name => ["content-type", "etag", "cache-control", "vary", "location", "allow"].includes(name)
  || name.startsWith("access-control-") || name.startsWith("x-vis-");
const createGateway = await openBoot({
  primary: await readFile(new URL(`pkg/${boot}`, base)),
  secondary: async (url, imports) => WebAssembly.instantiate(await readFile(url), imports),
});

// This function runs in the controlled page. Do not invent headers Fetch hides.
async function fetchReply(request, redirect = "manual", release) {
  const target = request.path + (request.query === undefined ? "" : `?${request.query}`);
  const stop = new AbortController();
  const deadline = AbortSignal.timeout(request.body_asset ? 120000
    : /\/(?:run|suggest|fs\/actions\/[^/]+)$/.test(request.path) ? 25000 : 6000);
  let bodyInput;
  if (request.body_asset) {
    if (request.body_asset !== "decision-archive") throw new Error("Unknown request asset.");
    const asset = await fetch("/__golden/decision-archive", { signal: deadline, redirect: "error" });
    if (!asset.ok) throw new Error("Stage the pinned archive with VIS_TEST_DECISION_ARCHIVE.");
    bodyInput = await asset.blob();
  } else if (request.body_base64 !== undefined) {
    bodyInput = Uint8Array.from(atob(request.body_base64), character => character.charCodeAt(0));
  } else if (request.body !== undefined) bodyInput = JSON.stringify(request.body);
  const response = await fetch(target, {
    method: request.method, headers: request.headers, redirect, cache: "no-store",
    signal: request.sse_until ? AbortSignal.any([stop.signal,deadline]) : deadline,
    body: bodyInput,
  });
  const type = response.headers.get("content-type")?.split(";", 1)[0];
  let body;
  if (type === "text/event-stream" && request.sse_until?.length) {
    const reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
    const frames = [];
    let buffer = "";
    try {
      while (!body) {
        const { value, done } = await reader.read();
        if (done) {
          body = { sse: frames, stopped: false };
          break;
        }
        buffer += value;
        let at;
        while ((at = buffer.indexOf("\n\n")) >= 0) {
          const lines = buffer.slice(0, at).split("\n");
          buffer = buffer.slice(at + 2);
          const fields = lines.filter(line => line && !line.startsWith("data:"));
          const parts = lines.filter(line => line.startsWith("data:")).map(line => line.slice(5).replace(/^ /, ""));
          const event = fields.find(line => line.startsWith("event:"))?.slice(6).replace(/^ /, "");
          let json;
          try { json = JSON.parse(parts.join("\n")); } catch {}
          if (release && json?.type === "subscription.ready") {
            const path = `/__golden/${release}-subscription`;
            release = null;
            const gate = await fetch(path, {method:"POST", cache:"no-store"});
            if (!gate.ok) throw new Error("Cannot release the scripted reply.");
          }
          if (fields.length || parts.length) frames.push({ fields, data: json === undefined ? { text: parts } : { json } });
          const conditions = Object.entries(request.sse_match ?? {});
          const stop = request.sse_until.find(kind => (kind === event || kind === json?.type)
            && conditions.every(([key, value]) => json?.[key] === value));
          if (stop) {
            body = { sse: frames, stopped: true, ...(conditions.length ? { stop_event: stop } : {}) };
            break;
          }
        }
      }
    } finally {
      stop.abort();
      await reader.cancel().catch(() => {});
      reader.releaseLock();
    }
  } else if (request.method === "GET" && request.path.endsWith("/snapshot") && response.status === 200) {
    // Keep only the public manifest, as the native recorder does. Check the
    // bytes before sending the summary to the shared replay comparison.
    const bytes = await response.arrayBuffer();
    if (bytes.byteLength < 16 || new TextDecoder().decode(bytes.slice(0,8)) !== "VISSNAP\0") {
      throw new Error("Invalid snapshot header.");
    }
    const head = new DataView(bytes);
    const length = head.getUint32(12);
    if (length > bytes.byteLength - 16) throw new Error("Short snapshot manifest.");
    const manifest = JSON.parse(new TextDecoder().decode(bytes.slice(16,16+length)));
    const digest = new Uint8Array(await crypto.subtle.digest("SHA-256",bytes.slice(16+length))).toHex();
    if (digest !== manifest.payload_sha256) throw new Error("Invalid snapshot digest.");
    body = {snapshot:{version:head.getUint32(8),manifest}};
  } else {
    const text = await response.text();
    if (text && type === "application/json" && request.path === "/openapi.json") {
      // The public schema has integer bounds outside the JavaScript safe range.
      body = { json_source: text };
    } else {
      body = text ? (type === "application/json" || type?.endsWith("+json") ? { json: JSON.parse(text) } : { text }) : { empty: true };
    }
  }
  return { status: response.status, type: response.type, redirected: response.redirected,
    url: response.url, headers: [...response.headers], body };
}

function shape({ status, headers, body }) {
  return { status, body, headers: Object.fromEntries(headers.filter(([name]) => goldenHeader(name))
    .map(([name, value]) => [name, name === "vary" ? value.split(",").map(item => item.trim()) : [value]])) };
}

function startDemo(facts, gates, host, archive) {
  return createServer(async (req, res) => {
    if (req.method === "GET" && req.url === "/__golden/decision-archive" && archive) {
      res.writeHead(200, { "Content-Type": "application/zip", "Content-Length": archive.size });
      await pipeline(createReadStream(archive.path), res).catch(() => {});
      return;
    }
    if (host && req.url === "/") res.setHeader("Set-Cookie",host.cookie + "; Path=/; HttpOnly; SameSite=Strict");
    if (host && req.url === "/broker/workspace") {
      if (req.method !== "POST" || req.headers.origin !== host.origin || !host.authorize(req) ||
          req.headers["x-vis-browser-capability"] !== "workspace") return res.writeHead(403).end();
      try {
        let count = 0;
        const parts = [];
        for await (const chunk of req) {
          if ((count += chunk.length) > 65536) return res.writeHead(413).end();
          parts.push(chunk);
        }
        const result = await host.native.read(JSON.parse(Buffer.concat(parts)));
        return res.writeHead(200,{"content-type":"application/json"}).end(JSON.stringify(result));
      } catch (error) {
        console.error(`Native workspace fixture refused: ${error.message}`);
        return res.writeHead(403).end();
      }
    }
    const gate = req.method === "POST" && gates.get(req.url);
    if (gate) {
      void writeFile(gate, "").then(() => res.writeHead(204).end(), () => res.writeHead(500).end());
      return;
    }
    if (req.url !== "/config.js") return serve(req, res, base);
    // Replace only the host facts for this test server. The worker and page use production code.
    res.writeHead(200, { "Content-Type": "text/javascript", "Cache-Control": "no-store" });
    res.end(`export const configFor = (token, location, BrowserConfig) => {
        const facts = ${JSON.stringify(facts)};
        const config = new BrowserConfig(token, location.hostname, Number(location.port));
        config.require_token = facts.require_token;
        config.db = facts.db;
        config.pid = facts.pid;
        config.set_engine(facts.version, facts.build);
        config.addresses = facts.addresses;
        return config;
      };`);
  });
}

function testGateway(port, facts) {
  const config = new BrowserConfig(token, "127.0.0.1", port);
  config.require_token = facts.require_token;
  config.db = facts.db;
  config.pid = facts.pid;
  config.set_engine(facts.version, facts.build);
  config.addresses = facts.addresses;
  config.set_openapi_loader(() => readFile(new URL("openapi.json.gz", base)));
  config.set_manual_loader(async file => {
    try { return await readFile(new URL(`vis-docs/${file}`, base)); }
    catch (error) { if (error.code !== "ENOENT") throw error; }
  });
  return createGateway(config);
}

async function boundary(core, request) {
  const target = request.path + (request.query === undefined ? "" : `?${request.query}`);
  const reply = await core.handle(request.method, target, Object.entries(request.headers).flat());
  try {
    const headers = reply.headers();
    const pairs = [];
    for (let i = 0; i < headers.length; i += 2) pairs.push(headers.slice(i, i + 2));
    const bytes = reply.take_bytes();
    return shape({ status: reply.status, headers: pairs,
      body: bytes?.length ? { json: JSON.parse(decoder.decode(bytes)) } : { empty: true } });
  } finally {
    reply.free();
  }
}

async function verifyCors(browser, core, origin) {
  const seen = [];
  const peer = createServer(async (req, res) => {
    seen.push({ method: req.method, headers: req.headers });
    try {
      // Use identity for this HTTP test peer. It does not write coded HTTP bodies.
      const { "accept-encoding": _coding, ...headersIn } = req.headers;
      const reply = await boundary(core, { method: req.method, path: req.url, headers: headersIn });
      const headers = Object.fromEntries(Object.entries(reply.headers).map(([name, values]) => [name, values.join(", ")]));
      res.writeHead(reply.status, {
        ...headers, "X-Hidden-Probe": "test", "Set-Cookie": "browser-probe=1; SameSite=Strict",
      });
      res.end(reply.body.json ? JSON.stringify(reply.body.json) : undefined);
    } catch {
      res.writeHead(500).end();
    }
  });
  try {
    const port = await listen(peer, 0);
    const response = await browser.evaluate(`(${fetchReply.toString()})({
      method: 'GET', path: 'http://127.0.0.1:${port}/openapi.json', headers: {
        authorization: 'Bearer ${token}', 'x-vis-protocol': '24', 'accept-encoding': 'identity'
      }
    }, 'follow')`);
    assert.equal(response.status, 200);
    assert.equal(response.type, "cors");
    const methods = seen.map(req => req.method);
    const noPreflight = browser.version.startsWith("webkit/") && methods.length === 1;
    assert.deepEqual(methods, noPreflight ? ["GET"] : ["OPTIONS", "GET"]);
    if (!noPreflight) {
      assert.equal(seen[0].headers.origin, origin);
      assert.equal(seen[0].headers["access-control-request-method"], "GET");
      assert.equal(seen[0].headers["access-control-request-headers"], "authorization,x-vis-protocol");
    }
    const actual = seen.at(-1).headers;
    assert.equal(actual.origin, origin);
    assert.equal(actual.authorization, `Bearer ${token}`);
    assert.equal(actual["x-vis-protocol"], "24");
    assert.notEqual(actual["accept-encoding"], "identity");
    const visible = new Map(response.headers);
    assert.ok(visible.get("etag"));
    assert.equal(visible.get("x-hidden-probe"), undefined);
    assert.equal(visible.get("set-cookie"), undefined);
    assert.equal(visible.get("access-control-allow-origin"), undefined);
    console.log(`CORS network peer: ${noPreflight ? "WebKit sent only GET" : "real OPTIONS and GET"}; ETag exposed, private headers hidden`);
  } finally {
    peer.close();
  }
}

// Use the same scripted vendor as native golden. No vendor domains are used.
async function startProvider(home, origin, release) {
  await mkdir(join(home, "workspace"));
  const envHome = join(home, "env");
  await mkdir(envHome);
  const child = spawn("bin/golden", ["provider", home], {
    env: { ...process.env, HOME: envHome, VIS_HOME: join(envHome, "vis"), VIS_GOLDEN_CORS_ORIGIN: origin,
      VIS_GOLDEN_BROWSER_TEXT_READY: release.includes("text") ? "1" : "0",
      VIS_GOLDEN_BROWSER_TOOL_READY: release.includes("tool") ? "1" : "0" },
    stdio: ["ignore", "pipe", "inherit"],
  });
  const exited = once(child, "close");
  async function stop() {
    child.kill();
    await exited;
  }
  try {
    const lines = createInterface({ input: child.stdout });
    const {value: endpoint} = await lines[Symbol.asyncIterator]().next();
    lines.close();
    assert.match(endpoint, /^http:\/\/127\.0\.0\.1:\d+\/v1$/);
    return { stop, endpoint };
  } catch (error) {
    await stop();
    throw error;
  }
}

async function replay(name, durable, stageProvider) {
  assert.match(name, /^[a-z0-9-]+$/);
  const fixture = `tests/golden/${name}.json`;
  const recording = await readFile(fixture, "utf8");
  const { engine, require_token, provider: usesProvider } = JSON.parse(recording);
  const namesProvider = recording.includes("${loopback_provider_url}");
  const home = await mkdtemp(join(tmpdir(), "vis-browser-golden-"));
  const tokenFile = join(home, "token");
  await writeFile(tokenFile, token, { mode: 0o600 });
  const facts = { ...engine, require_token, db: "/browser-golden/db.sqlite", pid: 1000000000, addresses: [] };
  // Keep each scripted reply live until its recorded subscription opens.
  const release = [];
  if (durable && stageProvider && usesProvider) {
    if (name.startsWith("read-populated-")) release.push("text", "tool");
    else if (name === "cover-session-fork") release.push("text");
  }
  const gates = new Map(release.map(kind=>[`/__golden/${kind}-subscription`,join(home,`browser-${kind}-ready`)]));
  const packages = process.env.VIS_BROWSER_RUNTIME_PACKAGES;
  const realHost = durable && stageProvider && packages && new Set([
    "cover-file-reads", "cover-session-run", "read-fresh-sessions", "read-populated-sessions",
  ]).has(name);
  const cookie = `vis_native_fixture=${randomBytes(24).toString("base64url")}`;
  const host = realHost ? {cookie,authorize: req => req.headers.cookie?.split(/; */).includes(cookie)} : null;
  const archivePath = name === "cover-decision-register" && process.env.VIS_TEST_DECISION_ARCHIVE;
  const archive = archivePath ? { path: archivePath, size: (await stat(archivePath)).size } : undefined;
  const server = startDemo(facts, gates, host, archive);
  let browser, core, runner, exit, provider;
  try {
    const port = await listen(server, 0);
    facts.addresses = [`http://192.0.2.1:${port}`, `http://192.0.2.2:${port}`];
    const origin = `http://127.0.0.1:${port}`;
    let selected;
    if (durable && stageProvider && (usesProvider || namesProvider || realHost)) {
      provider = await startProvider(home, origin, release);
    }
    if (provider && (usesProvider || realHost)) {
      const { runtime: language } = JSON.parse(await readFile("contract/engine/resources/META-INF/vis/distribution.json", "utf8"));
      if (host) {
        const nativeHome = join(home,"native");
        await mkdir(nativeHome,{mode:0o700});
        host.origin = origin;
        host.native = await nativeFixture(nativeHome,{binary:process.env.VIS_BROWSER_SNAPSHOT_NATIVE ?? "target/release/vis-micro",
          packages,runtime:language,endpoint:provider.endpoint,provider:"golden",model:"golden-chat",
          ...(name === "cover-file-reads" ? {fixtureMtime:1700000000} : {}),
        });
      }
      addRuntimeFixture(server, () => origin, true, host ? {
        authorize:host.authorize,
        // The populated read set keeps the same timed tool replies as the other
        // populated sets. Its runtime inventory and files still come from Vis.
        evaluate:name === "read-populated-sessions" ? undefined : host.native.evaluate,
      } : undefined);
      selected = { id: "golden", model: "golden-chat", style: "chat", endpoint: provider.endpoint,
        inputLimit:6144, pricing: { input: 5, output: 15 },
        runtime: { url: origin.replace("http:", "ws:") + "/runtime", language,
          ...(host ? {workspace:"/broker/workspace"} : {}),
          tool: { name: "py3", source_parameter: "code", description: "Run the session tool." } } };
    }
    browser = await openBrowser(home, `${origin}/`);
    core = testGateway(port, facts);
    console.log(`${name} on ${browser.version}`);
    assert.equal(await browser.evaluate("fetch('/healthz').then(r => r.status)"), 404, "No API before control");
    await browser.evaluate(`import('/page.js').then(m => m.start(${JSON.stringify(token)}, ${durable}, ${JSON.stringify(selected)}))`);
    assert.equal(await browser.evaluate("Boolean(navigator.serviceWorker.controller)"), true);
    runner = spawn("target/debug/examples/browser_replay", [fixture, origin, home, tokenFile], {
      env: { ...process.env, ...(provider && namesProvider ? { VIS_TEST_PROVIDER_PORT: new URL(provider.endpoint).port } : {}) },
      stdio: ["pipe", "pipe", "inherit"],
    });
    exit = once(runner, "exit");
    async function page(request, redirect) {
      const gate = request.path === "/v1/events" && request.sse_match?.turn_id ? release.shift() : undefined;
      const expression = `(${fetchReply.toString()})(${JSON.stringify(request)}, ${JSON.stringify(redirect)}, ${JSON.stringify(gate)})`;
      return browser.evaluate(expression, false, request.body_asset ? 125_000 : undefined);
    }
    for await (const line of createInterface({ input: runner.stdout })) {
      const request = JSON.parse(line);
      let reply;
      try {
        const observed = await page(request, "manual");
        if (request.body_asset && observed.status >= 400) {
          console.error(`${request.body_asset}: HTTP ${observed.status} ${JSON.stringify(observed.body)}`);
        }
        if (request.method === "OPTIONS") {
          assert.equal(observed.status, 204);
          assert.deepEqual(observed.body, { empty: true });
          assert.notEqual(new Map(observed.headers).get("access-control-allow-headers"),
            request.headers["access-control-request-headers"], "Fetch cannot set preflight headers");
          reply = await boundary(core, request);
          await verifyCors(browser, core, origin);
        } else if (request.path === "/v1/admin/status/" ||
            (request.path.startsWith("/docs/") && observed.type === "opaqueredirect")) {
          assert.equal(observed.type, "opaqueredirect");
          assert.equal(observed.status, 0);
          assert.deepEqual(observed.headers, []);
          const followed = await page(request, "follow");
          assert.equal(followed.status, 200);
          if (!browser.version.startsWith("webkit/")) assert.equal(followed.redirected, true);
          else if (!followed.redirected) console.log("WebKit followed the worker redirect without the redirected flag");
          reply = await boundary(core, request);
          assert.equal(reply.status, 301);
          assert.equal(reply.headers.location?.length, 1);
          assert.equal(followed.url, origin + reply.headers.location[0]);
          console.log("redirect: Fetch manual hides the raw 301 and Location; follow reaches 200");
        } else {
          reply = shape(observed);
        }
        runner.stdin.write(`${JSON.stringify({ reply })}\n`);
      } catch (error) {
        runner.stdin.write(`${JSON.stringify({ error: error.message })}\n`);
      }
    }
    const [code] = await exit;
    return code === 0;
  } finally {
    if (runner && runner.exitCode === null && runner.signalCode === null) {
      runner.kill();
      await exit;
    }
    core?.free();
    await browser?.close();
    server.close();
    await host?.native?.close();
    await provider?.stop();
    await rm(home, { recursive: true, force: true, maxRetries: 5 });
  }
}

const durable = args.includes("--durable");
const stageProvider = args.includes("--stage-provider");
const names = args.filter(arg => !arg.startsWith("--"));
for (const name of names.length ? names : ["health", "auth", "clients"]) {
  if (!await replay(name, durable, stageProvider)) process.exitCode = 1;
}
