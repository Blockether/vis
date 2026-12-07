// Test the unchanged pinned Companion web build against the browser gateway.
import assert from "node:assert/strict";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { listen, serveDemo } from "./serve.mjs";
import { openBrowser } from "./chromium.mjs";
import { addRuntimeFixture } from "./runtime-fixture.mjs";

const app = resolve(process.argv[2] ?? "target/companion-src/apps/vis-companion/dist-web");
const page = await readFile(join(app, "index.html"), "utf8");
const entry = /<script type="module" crossorigin src="(\/assets\/[A-Za-z0-9._-]+\.js)"><\/script>/;
assert.match(page,entry);
const token = "companion-loopback-private-fixture";
const title = "Browser Companion fixture";
const answer = "Companion fixture reply";
const viewAnswer = "Private input was received.";
const attachmentName = "companion-fixture.md";
const attachmentContent = "Companion attachment bytes.";
const fallback = [];
let requests = 0;
let origin, browser, start;
const server = createServer(async (req, res) => {
  const path = new URL(req.url, "http://localhost").pathname;
  if (path.startsWith("/v1/") || path === "/healthz") fallback.push([req.method, path]);
  // Only the hosted gateway installs a root worker on this origin. The
  // unchanged Companion may try to install its standalone push worker.
  if (/^\/sw(?:-register)?\.js$/.test(path)) return res.writeHead(404).end();
  if (path !== "/companion" && !/^\/assets\/[A-Za-z0-9._-]+$/.test(path)) {
    return serveDemo(req, res);
  }
  const file = path === "/companion" ? "index.html" : path.slice(1);
  try {
    // Attach this document's storage worker before the pinned app makes API calls.
    const body = file === "index.html" ? page.replace(entry, (_, script) => `<script type="module">
    const request = window.fetch;
    window.fixtureResponses = [];
    const record = (url, status) => fixtureResponses.push([new URL(url, location.href).pathname, status]);
    window.fetch = async (...args) => {
      const response = await request(...args);
      record(response.url || args[0]?.url || args[0], response.status);
      return response;
    };
    const open = XMLHttpRequest.prototype.open;
    XMLHttpRequest.prototype.open = function (method, url, ...options) {
      open.call(this, method, url, ...options);
      this.addEventListener('loadend', () => record(this.responseURL || url, this.status), {once:true});
    };
    await (${start});
    await import(${JSON.stringify(script)});
  </script>`) : await readFile(join(app, file));
    const mime = {html: "text/html", js: "text/javascript", css: "text/css", woff2: "font/woff2", svg: "image/svg+xml"};
    res.writeHead(200, {"content-type": mime[file.split(".").at(-1)] ?? "application/octet-stream",
      "cache-control": "no-store",
      ...(file === "index.html" ? {"content-security-policy":"connect-src 'self'"} : {}),
    }).end(body);
  } catch { res.writeHead(404).end(); }
});
const runtime = addRuntimeFixture(server, () => origin);
const vendor = createServer((req, res) => {
  res.setHeader("Access-Control-Allow-Origin", origin);
  res.setHeader("Access-Control-Allow-Headers", "authorization,content-type");
  res.setHeader("Access-Control-Allow-Methods", "POST");
  if (req.method === "OPTIONS") return res.writeHead(204).end();
  if (req.method !== "POST" || req.url !== "/v1/chat/completions") return res.writeHead(404).end();
  requests++;
  const chunks = [];
  req.on("data", chunk => chunks.push(chunk));
  req.on("end", () => {
    const {messages, tools} = JSON.parse(Buffer.concat(chunks).toString());
    const text = JSON.stringify(messages);
    const isInput = text.includes("Ask for the Companion fixture input.");
    let delta, finish = "stop";
    if (isInput && !messages.some(message => message.role === "tool")) {
      assert.equal(tools?.[0]?.function.name, "remote_eval");
      delta = {tool_calls:[{index:0,id:"companion-input",type:"function",function:{name:"remote_eval",
        arguments:JSON.stringify({source:"open fixture input"})}}]};
      finish = "tool_calls";
    } else {
      if (isInput) assert.match(text, /Scripted runtime output/);
      delta = {content:isInput ? viewAnswer : answer};
    }
    const frame = {model:"fixture",choices:[{index:0,delta,finish_reason:finish}]};
    res.writeHead(200, {"content-type":"text/event-stream"}).end(`data: ${JSON.stringify(frame)}\n\ndata: [DONE]\n\n`);
  });
});

const home = await mkdtemp(join(tmpdir(), "vis-browser-companion-"));
const run = code => browser.evaluate(`(() => {
  const view = window;
  const d = document;
  return ${code};
})()`);
async function waitFor(code, label) {
  const end = Date.now() + 10_000;
  while (Date.now() < end) {
    const value = await run(code);
    if (value) return value;
    await sleep(100);
  }
  const text = await run("d?.body?.innerText");
  assert.fail(`${label}: ${text?.slice(0, 800) ?? 'No client document'}`);
}
const select = selector => `d?.querySelector(${JSON.stringify(selector)})`;
async function click(expression, label) {
  await waitFor(`(() => { const node = ${expression}; if (!node || node.disabled) return false; node.click(); return true; })()`, label);
}
async function type(selector, value) {
  const node = select(selector);
  await waitFor(`(() => {
    const input = ${node};
    if (!input || input.disabled || !input.getClientRects().length) return false;
    input.focus();
    return d.activeElement === input;
  })()`, `Focus ${selector}`);
  await browser.call("Input.insertText", {text: value});
  await waitFor(`(${node})?.value === ${JSON.stringify(value)}`, `Type in ${selector}`);
}

try {
  origin = `http://127.0.0.1:${await listen(server, 0)}`;
  const endpoint = `http://127.0.0.1:${await listen(vendor, 0)}/v1`;
  browser = await openBrowser(home, `${origin}/`);
  if (!process.env.VIS_BROWSER) {
    await browser.call("Network.enable");
    await browser.call("Network.setBlockedURLs", {urlPatterns: [{urlPattern: "*://*:7890/*", block: true}]});
  }
  const config = {id:"fixture", style:"chat", endpoint, model:"fixture", key:"stand-in", runtime:{
    tool:{name:"remote_eval",source_parameter:"source",description:"Run the fixture."},
    url:origin.replace("http:", "ws:") + "/runtime",
  }};
  start = `import('/page.js').then(m => m.start(${JSON.stringify(token)}, true, ${JSON.stringify(config)}))`;
  const sid = await browser.evaluate(`(async () => {
    await (${start});
    const response = await fetch('/v1/sessions', {method: 'POST', headers: {
      authorization: 'Bearer ${token}', 'x-vis-protocol': '23', 'content-type': 'application/json',
    }, body: JSON.stringify({title: ${JSON.stringify(title)}, root: '/workspace'})});
    if (response.status !== 201) throw new Error(await response.text());
    return (await response.json()).id;
  })()`);
  await browser.call("Page.navigate", {url:`${origin}/companion`});
  await waitFor("location.pathname === '/companion' && view.fixtureResponses && view.navigator.serviceWorker.controller?.scriptURL.endsWith('/turn-worker.js')", "Control the Companion document");
  await click(select('[aria-label="Open preferences"]'), "Open Companion settings");
  const dialog = '[role="dialog"]';
  await click(select(`${dialog} [aria-label="Add a machine"]`), "Open the pairing form");
  const pairing = `vis://gateway?${new URLSearchParams({url: origin, token})}`;
  const pairingInput = `${dialog} [aria-label="Pairing link or machine address"]`;
  await type(pairingInput, pairing);
  await click(`Array.from(d.querySelectorAll('${dialog} button')).find(b => b.textContent.trim() === 'Pair')`, "Pair the gateway");
  const sessionButton = `Array.from(d.querySelectorAll('button')).find(b => b.textContent.includes(${JSON.stringify(title)}))`;
  await waitFor(`Boolean(${sessionButton})`, "List the seeded session after pairing");
  await click(select('[aria-label="Close Settings"]'), "Close settings");
  await click(sessionButton, "Open the seeded session");
  await waitFor("d.body.innerText.includes('Connected')", "Connect the session event stream");
  await type('textarea[aria-label="Message Vis"]', "Run the Companion text fixture.");
  await click(select('[aria-label="Send message"]'), "Send a text turn");
  await waitFor(`d.body.innerText.includes(${JSON.stringify(answer)})`, "Render the completed reply");
  await waitFor(`Boolean((${sessionButton}) && !(${sessionButton}).textContent.includes('LIVE'))`, "Clear the LIVE badge");
  for (const [path, status] of [["/v1/provider-presets", 200], ["/v1/machines/order", 200],
    [`/v1/sessions/${sid}/read`, 200], [`/v1/sessions/${sid}/artifacts`, 200], [`/v1/sessions/${sid}/turns`, 202]]) {
    await waitFor(`view.fixtureResponses.some(([path, status]) => path === ${JSON.stringify(path)} && status === ${status})`,
      `Companion must receive ${status} at ${path}`);
  }
  assert.equal(requests, 1, "One request reached the stand-in provider.");
  await click(`Array.from(d.querySelectorAll('button')).find(b =>
    /^New session on |^Actions for sessions in \\/workspace$/.test(b.getAttribute('aria-label') ?? ''))`,
    "Open the session create action");
  const create = `Array.from(d.querySelectorAll('button')).find(b => (b.getAttribute('aria-label') || b.textContent).trim() === 'New session')`;
  await click(create, "Create a session in Companion");
  await waitFor(`view.fixtureResponses.some(([path,status]) => path === '/v1/sessions' && status === 201)`, "Create returned 201");
  const fresh = await waitFor(`view.fixtureResponses.map(([path]) => path)
    .find(path => path.startsWith('/v1/sessions/') && path.endsWith('/read') && path.split('/')[3] !== ${JSON.stringify(sid)})?.split('/')[3]`,
    "Read the new session");
  await waitFor(`(() => {
    const input = d.querySelector('input[type="file"][aria-label="Choose attachment files"]');
    if (!input) return false;
    const selection = new view.DataTransfer();
    selection.items.add(new view.File([${JSON.stringify(attachmentContent)}],${JSON.stringify(attachmentName)},{type:'text/markdown'}));
    input.files = selection.files;
    input.dispatchEvent(new view.Event('change',{bubbles:true}));
    return true;
  })()`, "Pick an attachment");
  await waitFor(`Boolean(d.querySelector(${JSON.stringify(`[aria-label="Remove ${attachmentName}"]`)}))`, "Display the picked attachment");
  await type('textarea[aria-label="Message Vis"]', "Ask for the Companion fixture input.");
  await click(select('[aria-label="Send message"]'), "Send the View turn with the attachment");
  await waitFor("d.body.innerText.includes('Fixture question')", "Render the input View");
  await type('[role="dialog"] input[aria-required="true"]', "private fixture answer");
  await click(`Array.from(d.querySelectorAll('[role="dialog"] button')).find(b => b.textContent.trim() === 'Submit')`,
    "Submit the input View");
  await waitFor(`d.body.innerText.includes(${JSON.stringify(viewAnswer)})`, "Render the reply after the input View");
  await waitFor(`view.fixtureResponses.some(([path,status]) =>
    path === '/v1/sessions/'+${JSON.stringify(fresh)}+'/attachments' && status === 201)`,
    "The attachment upload returned 201");
  const stored = await browser.evaluate(`(async () => {
    const path = '/v1/sessions/'+${JSON.stringify(fresh)};
    const get = path => fetch(path,{headers:{authorization:'Bearer ${token}','x-vis-protocol':'23'}});
    const {turns} = await (await get(path+'/transcript')).json();
    const turn = turns.find(row => row.request === 'Ask for the Companion fixture input.');
    if (!turn) throw new Error("The submitted turn is missing.");
    const files = path+'/turns/'+turn.turn_id+'/attachments';
    const {attachments} = await (await get(files)).json();
    if (attachments?.length !== 1) throw new Error("The turn did not store one attachment.");
    return {name:attachments[0].filename, bytes:await (await get(files+'/'+attachments[0].id)).text()};
  })()`);
  assert.deepEqual(stored,{name:attachmentName,bytes:attachmentContent});
  assert.ok(runtime.calls.some(([,call])=>call.op==='eval' && call.source==='open fixture input'));
  assert.equal(requests,3,"One text request and two requests around the input View.");
  assert.deepEqual(fallback, [], "The Service Worker handled all gateway requests.");
  console.log(`${browser.version}: unchanged Companion pairs, lists the OPFS session, creates a session, sends turns, submits a View and stores the attachment`);
} finally {
  await browser?.close();
  for (const host of [vendor, server]) { host.closeAllConnections(); host.close(); }
  await rm(home, {recursive: true, force: true, maxRetries: 5});
}
