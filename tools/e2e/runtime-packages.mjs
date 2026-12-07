// Verify an installed package through the release gateway and a loopback model.
import assert from "node:assert/strict";
import { execFileSync, spawn } from "node:child_process";
import { once } from "node:events";
import { cp, mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";

const input = process.argv.slice(2);
const migration = input[0] === "--migration";
const askInput = input[0] === "--input";
const args = (migration || askInput ? input.slice(1) : input).map((arg) => resolve(arg));
if (args.length !== 4) {
  console.error("Usage: node tools/e2e/runtime-packages.mjs [--migration | --input] BINARY RESOURCES PACKAGE PROOF.json");
  process.exit(2);
}
const [binary, resources, pkg, proofPath] = args;
const desc = JSON.parse(await readFile(join(pkg, "vis-runtime.json"), "utf8"));
const proof = JSON.parse(await readFile(proofPath, "utf8"));
assert(desc.roles.includes("session"), "The unchanged package does not declare a session role.");
const tool = desc.session.tool;
const commands = new Map([
  ["Write a checkpoint.", [proof.save, proof.saved]],
  ["Run a cancellable block.", [proof.wait, null]],
]);
if (proof.service) commands.set("Call a host service.", [proof.service, proof.serviceOutput]);
if (askInput) assert(proof.input, "The proof must give a guest input call.");
const root = await mkdtemp(join(tmpdir(), "vis-package-e2e-"));
const home = join(root, "home");
const state = join(root, "state");
const work = join(root, "project");
const temp = join(root, "temp");
const db = join(root, "db");
const prefix = join(state, "runtimes", desc.id);
let cancelledStream = false;
let sawPackageSnapshot = false;
const model = "runtime-proof";
const server = createServer(async (req, res) => {
  try {
    if (req.url === "/v1/models") {
      res.setHeader("content-type", "application/json");
      res.end(JSON.stringify({ object: "list", data: [{ id: model, object: "model", created: 0, owned_by: "fixture" }] }));
      return;
    }
    assert.equal(req.url, "/v1/chat/completions");
    const chunks = [];
    for await (const chunk of req) chunks.push(chunk);
    const body = JSON.parse(Buffer.concat(chunks).toString());
    const intro = desc.session.presentation?.context_intro;
    if (intro && !sawPackageSnapshot) {
      sawPackageSnapshot = body.messages.some((message) => message.role === "system"
        && JSON.stringify(message.content).includes(JSON.stringify(`${intro}\n\`\`\`json\n`).slice(1, -1)));
      assert(sawPackageSnapshot, "The model did not receive the selected package snapshot intro.");
    }
    const prompts = ["Print a text answer.", ...commands.keys()];
    const index = body.messages.findLastIndex((message) => message.role === "user"
      && prompts.some((name) => JSON.stringify(message.content).includes(name)));
    const input = JSON.stringify(body.messages[index]?.content ?? "");
    const command = [...commands].find(([name]) => input.includes(name));
    const id = `proof-call-${prompts.findIndex((name) => input.includes(name))}`;
    const result = body.messages.slice(index + 1).find((message) => message.role === "tool"
      && message.tool_call_id === id);
    let delta = { content: "Runtime proof text." };
    let finish = "stop";
    if (command && !result) {
      assert(body.tools.some(({ function: info }) => info.name === tool.name));
      delta = { tool_calls: [{ index: 0, id, type: "function", function: {
        name: tool.name, arguments: JSON.stringify({ [tool.source_parameter]: command[1][0] }),
      } }] };
      finish = "tool_calls";
      if (command[1][1] === null) cancelledStream = true;
    } else if (command) {
      const output = JSON.stringify(result.content);
      delta = { content: output.includes(command[1][1]) ? "Runtime proof tool." : `Runtime proof tool failed: ${output}` };
    }
    res.writeHead(200, { "content-type": "text/event-stream" });
    const frame = (part, reason) => res.write(`data: ${JSON.stringify({
      id: "runtime-proof", model, created: 0, object: "chat.completion.chunk",
      choices: [{ index: 0, delta: part, finish_reason: reason }],
    })}\n\n`);
    frame({ role: "assistant" }, null);
    frame(delta, null);
    frame({}, finish);
    res.end("data: [DONE]\n\n");
  } catch (error) {
    res.writeHead(400, { "content-type": "application/json" });
    res.end(JSON.stringify({ error: { message: String(error) } }));
  }
});

let gateway;
let gatewayExit;
let base;
let log = "";
async function call(path, body) {
  const headers = { accept: "application/json", "accept-encoding": "identity" };
  const token = (await readFile(join(state, "gateway.token"), "utf8")).trim();
  headers.authorization = `Bearer ${token}`;
  if (path.startsWith("/v1/")) {
    Object.assign(headers, { "x-vis-client": "vis-tui",
      "x-vis-client-version": "0.9.2", "x-vis-protocol": "24", "x-vis-min-gateway-protocol": "24" });
  }
  if (body !== undefined) headers["content-type"] = "application/json";
  const reply = await fetch(base + path, { method: body === undefined ? "GET" : "POST", headers,
    body: body === undefined ? undefined : JSON.stringify(body), signal: AbortSignal.timeout(120000) })
    .catch((cause) => { throw new Error(`Request failed: ${path}`, { cause }); });
  const value = await reply.json();
  assert(reply.ok, `${path}: HTTP ${reply.status}: ${JSON.stringify(value)}`);
  return value;
}

async function until(test, description) {
  const deadline = Date.now() + 120000;
  let last;
  while (Date.now() < deadline) {
    try { if (await test()) return; } catch (error) { last = error; }
    await sleep(50);
  }
  throw new Error(description, { cause: last });
}

async function start() {
  const probe = createServer();
  probe.listen(0, "127.0.0.1");
  await once(probe, "listening");
  const { port } = probe.address();
  assert(port !== 7890);
  await new Promise((done) => probe.close(done));
  gateway = spawn(binary, ["gateway", "start", "--host", "127.0.0.1", "--port", String(port), "--db", db, "--require-token"], {
    cwd: root, env: { HOME: home, VIS_HOME: state, TMPDIR: temp, PATH: "/usr/bin:/bin", VIS_GATEWAY_RESOURCES: resources },
    stdio: ["ignore", "pipe", "pipe"],
  });
  gatewayExit = once(gateway, "exit");
  for (const stream of [gateway.stdout, gateway.stderr]) stream.on("data", (n) => { log = (log + n).slice(-20000); });
  base = `http://127.0.0.1:${port}`;
  await until(async () => (await call("/readyz")).pid === gateway.pid, "The test gateway did not become ready.");
}

async function stop() {
  if (!gateway) return;
  const child = gateway;
  gateway = undefined;
  child.kill("SIGTERM");
  const kill = setTimeout(() => child.kill("SIGKILL"), 5000);
  try { await gatewayExit; } finally { clearTimeout(kill); }
}

async function submit(path, request) {
  const result = await call(path + "/turns", { request, idempotency_key: request });
  return `${path}/turns/${result.turn_id}`;
}

async function check(path, want) {
  let result;
  await until(async () => {
    result = await call(path);
    return ["completed", "failed", "cancelled", "suspended"].includes(result.status);
  }, "The turn did not finish.");
  assert.equal(result.status, "completed", JSON.stringify(result));
  assert(JSON.stringify(result.content).includes(want), JSON.stringify(result));
}

async function checkInput(path) {
  let result, failure, form;
  const execution = call(path + "/run", { code: proof.input }).then(
    (value) => { result = value; }, (error) => { failure = error; },
  );
  await until(async () => {
    const inputs = await call(path + "/views/input");
    form = inputs.requests.find((row) => row.title === "Runtime proof name");
    return form || result || failure;
  }, "The guest input call did not finish or open a View.");
  if (failure) throw failure;
  assert(form, `Unexpected guest input result: ${JSON.stringify(result)}`);
  await call(`${path}/views/${form.id}/actions`, { action: "submit", values: { name: "Robin" } });
  await execution;
  if (failure) throw failure;
  assert(!result.is_error && result.result.includes("Answer: Robin"), JSON.stringify(result));
  assert.deepEqual((await call(path + "/views/input")).requests, []);
  console.log("Guest input passed.");
}

async function checkMigration(session, path) {
  const [old] = desc.session.state.migrates_from ?? [];
  assert.match(old, /^[a-f0-9]{64}$/);
  assert.match(session.id, /^[a-f0-9-]{36}$/);
  const sqlite = (sql) => execFileSync("sqlite3", [join(db, "store.db"), sql], { encoding: "utf8" }).trim();
  const key = `id='${session.id}'`;
  const pin = () => sqlite(`SELECT runtime_artifact_digest FROM session_soul WHERE ${key}`);
  const stateFile = join(state, "runtime-state", session.id);
  await stop();
  const reviewed = pin();
  assert(reviewed.startsWith(desc.version + "/"));
  sqlite(`UPDATE session_soul SET runtime_artifact_digest='${old}' WHERE ${key}`);
  const saved = await readFile(stateFile);
  const corrupt = Buffer.from(saved);
  corrupt[corrupt.length - 1] ^= 1;
  await writeFile(stateFile, corrupt);
  await start();
  await assert.rejects(call(path + "/run", { code: proof.restore }), /HTTP 409:.*runtime-state-migration/);
  assert.equal(pin(), old);
  assert.deepEqual(await readFile(stateFile), corrupt);
  await stop();
  await writeFile(stateFile, saved);
  await start();
  const oldStore = join(state, "sandbox", `${session.id}.py.snapshot`);
  await mkdir(oldStore, { recursive: true });
  await assert.rejects(call(path + "/run", { code: proof.restore }), /HTTP 409:.*runtime-state-migration/);
  assert.equal(pin(), old);
  assert.deepEqual(await readFile(stateFile), saved);
  await rm(oldStore, { recursive: true });
  const result = await call(path + "/run", { code: proof.restore });
  assert.equal(result.is_error, false, JSON.stringify(result));
  assert(result.result.includes(proof.saved), JSON.stringify(result));
  assert.equal(pin(), reviewed);
  console.log("A refused restore kept the old pin; a verified restore set the new pin.");
}

try {
  for (const dir of [home, state, work, temp]) await mkdir(dir);
  await mkdir(prefix, { recursive: true });
  const installed = join(prefix, desc.version);
  await cp(pkg, installed, { recursive: true, preserveTimestamps: true });
  const pinFile = join(installed, "pin-proof.txt");
  await writeFile(pinFile, "original bytes\n");
  await writeFile(join(work, "proof.txt"), "SESSION-ROOT-SERVICE-PROOF\n");
  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  await writeFile(join(state, "config.yml"), `runtime: ${desc.id}
providers:
  - id: fixture
    base_url: http://127.0.0.1:${server.address().port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: ${model}
        is_tools_supported: true
`);
  await start();
  const catalog = await call("/v1/runtimes");
  assert(catalog.runtimes.some((row) => row.id === desc.id && row.version === desc.version && row.available));
  const session = await call("/v1/sessions", { root: work, channel: "tui" });
  assert.equal(session.runtime_id, desc.id);
  const path = `/v1/sessions/${session.id}`;
  await check(await submit(path, "Print a text answer."), "Runtime proof text.");
  console.log("Text turn passed.");
  // Wait for the metadata cache to accept this file on a supported filesystem.
  await sleep(1100);
  await check(await submit(path, "Print a text answer. Check the reviewed package."), "Runtime proof text.");
  await check(await submit(path, "Print a text answer. Use the same reviewed package."), "Runtime proof text.");
  await writeFile(pinFile, "Original bytes\n");
  await assert.rejects(submit(path, "Print a text answer. Refuse the changed package."), /HTTP 409:.*runtime-package-unavailable/);
  await writeFile(pinFile, "original bytes\n");
  console.log("Admission refused a one-byte change to an installed file.");
  if (sawPackageSnapshot) console.log("Pinned package snapshot intro passed.");
  await check(await submit(path, "Write a checkpoint."), "Runtime proof tool.");
  console.log("Tool turn passed.");
  if (proof.service) {
    await check(await submit(path, "Call a host service."), "Runtime proof tool.");
    console.log("Session host service passed.");
  }
  const running = await submit(path, "Run a cancellable block.");
  await until(async () => {
    try { await readFile(join(work, "entered")); return cancelledStream; } catch { return false; }
  }, "The guest did not enter the cancellable block.");
  await call(running + "/cancel", {});
  await until(async () => (await call(running)).status === "cancelled", "The turn did not cancel.");
  console.log("Turn cancellation passed.");
  await stop();
  await start();
  const restored = await call(path + "/run", { code: proof.restore });
  assert.equal(restored.is_error, false, JSON.stringify(restored));
  assert(restored.result.includes(proof.saved), JSON.stringify(restored));
  console.log(`${desc.id}@${desc.version}: text, tool, cancel and checkpoint restart passed`);
  if (migration) await checkMigration(session, path);
  if (askInput) await checkInput(path);
} catch (error) {
  const token = await readFile(join(state, "gateway.token"), "utf8").catch(() => "");
  console.error(token.trim() ? log.replaceAll(token.trim(), "[token]") : log);
  throw error;
} finally {
  await stop();
  server.closeAllConnections();
  await new Promise((done) => server.close(done));
  await rm(root, { force: true, recursive: true });
}
