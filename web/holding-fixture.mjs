// Loopback provider and browser helpers for the hosting checks.
import assert from "node:assert/strict";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { openBrowser } from "./chromium.mjs";
import { listen, serveDemo, serveFull } from "./serve.mjs";
import { hostingPolicy } from "./hosting-policy.mjs";

// Follow the gateway protocol in the vendored contract, not a copied number.
const contract = JSON.parse(await readFile(new URL("../contract/schema/gateway.json", import.meta.url), "utf8"));
export const protocol = String(contract.$defs.handshake.properties.protocol.const);

export async function until(read, description, ms = 10_000) {
  const deadline = performance.now() + ms;
  do {
    const value = await read();
    if (value) return value;
    await sleep(30);
  } while (performance.now() < deadline);
  assert.fail(description);
}

export async function withHost(scenario, { full = false, assets } = {}) {
  const serve = full ? serveFull : serveDemo;
  const calls = new Map(), waiting = new Map();
  const home = await mkdtemp(join(tmpdir(), "vis-browser-hosting-"));
  const server = createServer((req, res) => {
    res.setHeader("Content-Security-Policy", hostingPolicy);
    if (req.url === "/fixture.html") {
      res.writeHead(200, { "content-type": "text/html", "cache-control": "no-store" });
      res.end("<!doctype html><title>Hosting fixture</title><body>Hosting fixture</body>");
    } else if (req.method === "POST" && req.url === "/fixture/v1/chat/completions") {
      receive(req, res).catch(error => res.destroy(error));
    } else if (!assets?.(req, res)) void serve(req, res);
  });
  function answer(res, prompt) {
    res.writeHead(200, { "content-type": "text/event-stream", "cache-control": "no-store" });
    res.write(`data: ${JSON.stringify({ model: "fixture", choices: [{index: 0, delta: {content: "Reply: "}, finish_reason: null}] })}\n\n`);
    res.end(`data: ${JSON.stringify({ model: "fixture", choices: [{index: 0, delta: {content: prompt}, finish_reason: "stop"}] })}\n\ndata: [DONE]\n\n`);
  }
  async function receive(req, res) {
    let body = "";
    for await (const chunk of req) body += chunk;
    const message = JSON.parse(body).messages.findLast(row => row.role === "user").content;
    const prompt = typeof message === "string" ? message : message.map(row => row.text).join(" ");
    const count = (calls.get(prompt) ?? 0) + 1;
    calls.set(prompt, count);
    if ((prompt.startsWith("Hold ") && count === 1) || prompt.startsWith("Cancel ")) {
      const finish = () => answer(res, prompt);
      waiting.set(prompt, finish);
      res.on("close", () => { if (waiting.get(prompt) === finish) waiting.delete(prompt); });
    } else answer(res, prompt);
  }
  let browser;
  try {
    const origin = `http://127.0.0.1:${await listen(server, 0)}`;
    const address = origin + "/fixture.html";
    browser = await openBrowser(home, address);
    const token = "hosting-fixture-token";
    const provider = { id: "fixture", endpoint: origin + "/fixture/v1", model: "fixture", style: "chat", resumeScope: "hosting-fixture" };
    const start = (tab = browser, profile = provider) => tab.evaluate(`import('/page.js').then(m =>
      m.start(${JSON.stringify(token)}, true, ${JSON.stringify(profile)})).then(() => null, error => error.code ?? error.message)`);
    const gateway = (path, method, data, tab = browser) => tab.evaluate(`(async () => {
      const response = await fetch(${JSON.stringify(path)}, { method: ${JSON.stringify(method)},
        signal: AbortSignal.timeout(10000), headers: { authorization: 'Bearer ${token}', 'x-vis-protocol': '${protocol}',
          'content-type': 'application/json' }, body: ${JSON.stringify(JSON.stringify(data))} });
      const text = await response.text();
      try { return [response.status, JSON.parse(text)]; } catch { return [response.status, text]; }
    })()`);
    const session = async (title = "Hosted fixture") => {
      const [status, row] = await gateway("/v1/sessions", "POST", { title, root: "/workspace" });
      assert.equal(status, 201, JSON.stringify(row));
      return row.id;
    };
    const turn = async (sid, request) => {
      const [status, row] = await gateway(`/v1/sessions/${sid}/turns`, "POST", { request });
      assert.equal(status, 202, JSON.stringify(row));
      return row.turn_id;
    };
    const end = async (sid, tid, status) => {
      let last;
      try {
        return await until(async () => {
          const [code, row] = await gateway(`/v1/sessions/${sid}/turns/${tid}`);
          last = [code, row];
          if (code === 404) return false; // A queued turn can be absent until it starts.
          assert.equal(code, 200, JSON.stringify(row));
          return row.status === status && row;
        }, `Turn ${tid} did not reach ${status}.`);
      } catch (error) {
        const queue = await gateway(`/v1/sessions/${sid}/turns`).catch(String);
        // The stack keeps the first message, so add the state in a new error.
        throw new Error(`${error.message} Last: ${JSON.stringify(last).slice(0, 2000)} Turns: ${JSON.stringify(queue).slice(0, 4000)}`,
          {cause: error});
      }
    };
    const sql = (text, values = [], database = "sql", sid) => browser.evaluate(`(async () => {
      const { storagePort, connectStore } = await import('/storage.js');
      const store = connectStore(storagePort());
      try { return JSON.parse(await store.call(${JSON.stringify(JSON.stringify({op:database, sid, statements:[{sql:text, values}]}))})); }
      finally { store.close(); }
    })()`);
    await scenario({ browser, origin, address, token, calls, waiting, start, gateway, session, turn, end, sql });
  } finally {
    await browser?.close();
    server.closeAllConnections();
    if (server.listening) await new Promise(done => server.close(done));
    await rm(home, {recursive: true, force: true, maxRetries: 5});
  }
}
