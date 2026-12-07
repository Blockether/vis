// Run the hosted browser shape with a private identity and provider fixture.
import assert from "node:assert/strict";
import { createHash, randomBytes } from "node:crypto";
import { mkdir, mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { pathToFileURL } from "node:url";
import { nativeFixture } from "./native-fixture.mjs";
import { addRuntimeFixture } from "./runtime-fixture.mjs";
import { openBrowser } from "./chromium.mjs";
import { listen, serveDemo, serveFull } from "./serve.mjs";

export async function hosted(nativeOptions) {
const secret = () => randomBytes(32).toString("base64url");
const challenge = verifier => createHash("sha256").update(verifier).digest("base64url");
const limit = 1024 * 1024;
const providerKey = secret();
const directKey = secret();
const gatewayKey = secret();
const flows = new Map(), codes = new Map(), sessions = new Set();
const reply = "Reply from the hosted provider fixture.";
const echo = { relay: 0, direct: 0 };
let app, peer, browser, native;
const textPrompt = "Run the hosted fixture.";
const toolPrompt = "Read the fixture in its native runtime.";
const viewPrompt = "Ask for the fixture View input.";
const finalPrompt = "Continue the imported fixture.";
const accepted = req => sessions.has(cookie(req,"vis_session"));

async function bytes(stream) {
  const chunks = [];
  let size = 0;
  for await (const chunk of stream) {
    size += chunk.length;
    if (size > limit) throw new Error("Fixture input exceeds the limit.");
    chunks.push(chunk);
  }
  return Buffer.concat(chunks);
}
function cookie(req, name) {
  return req.headers.cookie?.split(/; */).find(pair => pair.startsWith(name + "="))?.slice(name.length + 1);
}
function endpoint(handler) {
  return createServer((req, res) => void handler(req, res).catch(() => {
    if (!res.headersSent) res.writeHead(500).end();
    else res.destroy();
  }));
}
const vendor = endpoint(async (req, res) => {
  const url = new URL(req.url, peer);
  if (req.method === "GET" && url.pathname === "/authorize") {
    if (url.searchParams.get("redirect_uri") !== app + "/auth/callback") return res.writeHead(400).end();
    const code = secret();
    codes.set(code, url.searchParams.get("code_challenge"));
    const query = new URLSearchParams({code, state:url.searchParams.get("state")});
    return res.writeHead(302,{location:`${app}/auth/callback?${query}`,"cache-control":"no-store"}).end();
  }
  if (req.method === "POST" && url.pathname === "/token") {
    const {code, verifier} = JSON.parse(await bytes(req));
    const expected = codes.get(code);
    codes.delete(code);
    return res.writeHead(expected && expected === challenge(verifier) ? 200 : 400,
      {"content-type":"application/json"}).end(JSON.stringify({subject:"fixture-account"}));
  }
  if (url.pathname !== "/v1/chat/completions") return res.writeHead(404).end();
  if (req.headers.origin === app) {
    res.setHeader("Access-Control-Allow-Origin", app);
    res.setHeader("Access-Control-Allow-Headers", "authorization,content-type");
    res.setHeader("Access-Control-Allow-Methods", "POST");
    if (req.method === "OPTIONS") return res.writeHead(204).end();
  }
  if (req.method !== "POST" || req.headers.cookie) return res.writeHead(400).end();
  const direction = req.headers.authorization === `Bearer ${providerKey}` ? "relay"
    : req.headers.authorization === `Bearer ${directKey}` && req.headers.origin === app ? "direct"
    : native && req.headers.authorization === "Bearer browser-native-loopback" ? "native" : null;
  if (!direction) return res.writeHead(401).end();
  const body = JSON.parse(await bytes(req));
  const last = body.messages.findLastIndex(row => row.role === "user");
  const prompt = body.messages[last]?.content;
  const promptText = Array.isArray(prompt) ? prompt.map(block=>block.text).filter(Boolean).join(" ") : prompt;
  let content = reply, source;
  if (nativeOptions && [toolPrompt,viewPrompt].some(text=>promptText?.includes(text))) {
    const view = promptText.includes(viewPrompt);
    const result = body.messages.slice(last+1).find(row=>row.role==="tool");
    if (!result) source = view ? "open fixture input" : 'print(open("golden.txt").read().strip())';
    else {
      assert.match(result.content,view ? /Scripted runtime output/ : /Golden file/);
      content = view ? "View input received." : "Native runtime result received.";
    }
  } else if (nativeOptions && promptText?.includes(finalPrompt)) {
    assert.ok(body.messages.some(row=>JSON.stringify(row.content).includes("Native runtime result received.")));
    content = "Native continuation complete.";
  } else assert.equal(promptText,textPrompt);
  echo[direction] = (echo[direction] ?? 0) + 1;
  const delta = source ? {tool_calls:[{index:0,id:"fixture-call",type:"function",function:{name:"py3",arguments:JSON.stringify({code:source})}}]} : {content};
  const row = {model:"fixture",choices:[{index:0,delta,finish_reason:source ? "tool_calls" : "stop"}]};
  res.writeHead(200,{"content-type":"text/event-stream","cache-control":"no-store"})
    .end(`data: ${JSON.stringify(row)}\n\ndata: [DONE]\n\n`);
});
const host = endpoint(async (req, res) => {
  const url = new URL(req.url, app);
  if (req.method === "GET" && url.pathname === "/auth/start") {
    const state = secret(), verifier = secret();
    flows.set(state, verifier);
    const query = new URLSearchParams({redirect_uri:app + "/auth/callback",state,code_challenge:challenge(verifier)});
    return res.writeHead(302,{location:`${peer}/authorize?${query}`,"cache-control":"no-store",
      "set-cookie":`vis_flow=${state}; Path=/auth; HttpOnly; SameSite=Lax`}).end();
  }
  if (req.method === "GET" && url.pathname === "/auth/callback") {
    const state = url.searchParams.get("state");
    const verifier = flows.get(state);
    if (!verifier || cookie(req,"vis_flow") !== state) return res.writeHead(400).end();
    flows.delete(state);
    const response = await fetch(peer + "/token",{method:"POST",redirect:"error",
      body:JSON.stringify({code:url.searchParams.get("code"),verifier})});
    if (!response.ok || (await response.json()).subject !== "fixture-account") return res.writeHead(401).end();
    const session = secret();
    sessions.add(session);
    return res.writeHead(302,{location:"/","cache-control":"no-store",
      "set-cookie":`vis_session=${session}; Path=/; HttpOnly; SameSite=Lax`}).end();
  }
  if (url.pathname === "/broker/model") {
    if (req.method !== "POST" || req.headers.origin !== app || !sessions.has(cookie(req,"vis_session"))) {
      return res.writeHead(401).end();
    }
    if (req.headers["x-vis-provider-path"] !== "/v1/chat/completions" || req.headers.authorization) {
      return res.writeHead(400).end();
    }
    const body = await bytes(req);
    const controller = new AbortController();
    res.on("close", () => controller.abort());
    const upstream = await fetch(peer + "/v1/chat/completions",{method:"POST",body,redirect:"error",
      headers:{authorization:`Bearer ${providerKey}`,"content-type":"application/json"},signal:controller.signal});
    res.writeHead(upstream.status,{"content-type":"text/event-stream","cache-control":"no-store"});
    for await (const chunk of upstream.body) if (!res.write(chunk)) {
      await new Promise(resolve => { res.once("drain",resolve); res.once("close",resolve); });
    }
    return res.end();
  }
  return (process.env.VIS_BROWSER_EDITION === "full" ? serveFull : serveDemo)(req,res);
});

const home = await mkdtemp(join(tmpdir(), "vis-browser-hosted-"));
try {
  app = `http://127.0.0.1:${await listen(host,0)}`;
  peer = `http://127.0.0.1:${await listen(vendor,0)}`;
  if (nativeOptions) {
    const {runtime: language} = JSON.parse(await readFile("contract/engine/resources/META-INF/vis/distribution.json", "utf8"));
    const nativeHome = join(home,"native");
    await mkdir(nativeHome,{mode:0o700});
    native = await nativeFixture(nativeHome,{...nativeOptions,endpoint:peer + "/v1",provider:"fixture",model:"fixture",runtime:language});
    addRuntimeFixture(host,()=>app,false,{authorize:accepted,evaluate:native.evaluate});
  }
  browser = await openBrowser(home, app + "/");
  const evaluate = fn => browser.evaluate(`(${fn})()`);
  const withHeaders = {"content-type":"application/json","x-vis-protocol":"24",authorization:`Bearer ${gatewayKey}`};
  const profile = {id:"fixture",style:"chat",model:"fixture",endpoint:peer + "/v1"};
  const ask = async () => {
    const out = await browser.evaluate(`(async () => {
      const headers = ${JSON.stringify(withHeaders)};
      const send = (path, body) => fetch(path,{headers,method:"POST",body:JSON.stringify(body)});
      const created = await send("/v1/sessions",{title:"Hosted smoke",root:"/workspace"});
      if (created.status !== 201) throw new Error("Session create refused: " + created.status);
      const {id} = await created.json();
      const turn = await send("/v1/sessions/"+id+"/turns",{request:"Run the hosted fixture."});
      if (turn.status !== 202) throw new Error("Turn refused: " + turn.status);
      const {turn_id} = await turn.json();
      return "/v1/sessions/"+id+"/turns/"+turn_id;
    })()`);
    for (let n = 0; n < 80; n++) {
      const text = await browser.evaluate(`fetch(${JSON.stringify(out)},{headers:${JSON.stringify(withHeaders)}}).then(r=>r.text())`);
      if (text.includes(reply)) return;
      await sleep(100);
    }
    assert.fail("The browser did not save the hosted reply.");
  };
  assert.equal(await evaluate(() => fetch("/broker/model", {method:"POST"}).then(r => r.status)),401);
  await browser.call("Page.navigate",{url:app + "/auth/start"});
  for (let n = 0; n < 80 && !sessions.size; n++) await sleep(50);
  assert.equal(sessions.size,1);
  for (let n = 0; n < 80 && !await evaluate(() => location.pathname === "/" && document.readyState === "complete").catch(() => false); n++) await sleep(50);
  assert.equal(await evaluate(() => document.cookie.includes("vis_session")), false);
  assert.equal(await evaluate(() => fetch("/auth/callback?state=unknown&code=unknown").then(r => r.status)),400);
  for (const [status, origin] of [[401,peer],[400,app]]) {
    assert.equal((await fetch(app + "/broker/model",{method:"POST",
      headers:{origin,cookie:`vis_session=${[...sessions][0]}`}})).status,status);
  }
  const start = opts => browser.evaluate(`import('/page.js').then(m=>m.start(${JSON.stringify(gatewayKey)},true,${JSON.stringify(opts)}))`);
  if (native) {
    const language = native.runtime;
    const selected = {...profile,relay:"/broker/model",runtime:{url:app.replace("http:","ws:") + "/runtime",language,
      tool:{name:"py3",source_parameter:"code",description:"Run the session tool."}}};
    const sentAt = Date.now();
    await start({...profile,relay:"/broker/model"});
    const browserApi = async (path, method, data, expected, binary = false) => {
      const args = {path,method,body:JSON.stringify(data),headers:withHeaders,binary};
      const [status,reply] = await browser.evaluate(`(async ({path,method,body,headers,binary})=>{
        const r = await fetch(path,{method,body,headers,signal:AbortSignal.timeout(12000)});
        return [r.status,binary && r.ok ? new Uint8Array(await r.arrayBuffer()).toBase64() : await r.json()];
      })(${JSON.stringify(args)})`);
      assert.equal(status,expected,JSON.stringify(reply));
      return reply;
    };
    const preset = await browserApi("/v1/providers","POST",{id:"ollama",base_url:selected.endpoint},200);
    assert.ok(preset.providers.some(row=>row.id === "ollama" && row.base_url === selected.endpoint));
    // Updating the directory did not grant a connection. The app pairs the route.
    await start(selected);
    const until = async (read, accept, message) => {
      let value;
      for (let n=0;n<350;n++) {
        value = await read();
        if (accept(value)) return value;
        await sleep(100);
      }
      assert.fail(`${message} ${JSON.stringify(value)}`);
    };
    const {id} = await browserApi("/v1/sessions","POST",{title:"Hosted end-to-end",runtime_id:language,root:"/workspace"},201);
    const sid = `/v1/sessions/${id}`;
    const submit = async (request, attachments) => (await browserApi(`${sid}/turns`,"POST",{request,attachments},202)).turn_id;
    const wait = async (turn, text) => until(() => browserApi(`${sid}/turns/${turn}`,"GET",undefined,200),detail=>{
      assert.ok(!["failed","cancelled"].includes(detail.status),JSON.stringify(detail));
      return detail.status === "completed" && JSON.stringify(detail.content).includes(text);
    },"The browser turn did not finish.");
    await wait(await submit(textPrompt),reply);
    const file = Buffer.from("Hosted attachment bytes.\n");
    await wait(await submit(toolPrompt,[{filename:"hosted.txt",media_type:"text/plain",base64:file.toString("base64")}]),"Native runtime result received.");
    // Chromium keeps the shared gateway through a reload of its only page, so
    // the open View turn continues. Firefox and WebKit stop the gateway with
    // the page, and the new gateway reports the open turn as cancelled.
    const shared = !process.env.VIS_BROWSER;
    const openTurn = await submit(viewPrompt);
    const requests = `${sid}/views/input`;
    const open = await until(()=>browserApi(requests,"GET",undefined,200),row=>row.requests?.length,"The runtime did not open an input View.");
    await evaluate(() => {window.beforeHostedReload = true;});
    await browser.call("Page.reload");
    await until(()=>evaluate(() => document.readyState === "complete" && !window.beforeHostedReload).catch(()=>false),Boolean,"The page did not reload.");
    await start(selected);
    const picker = () => browserApi("/v1/provider-presets","GET",undefined,200);
    assert.ok(!(await picker()).presets.some(row=>row.id === "ollama"), "The preset survived reload.");
    const removed = await browserApi("/v1/providers/ollama","DELETE",undefined,200);
    assert.equal(removed.is_removed,true);
    assert.ok((await picker()).presets.some(row=>row.id === "ollama"));
    let viewTurn = openTurn, first = open;
    if (shared) {
      const after = await browserApi(requests,"GET",undefined,200);
      if (after.requests?.[0]?.id !== open.requests[0].id) {
        const detail = await browserApi(`${sid}/turns/${openTurn}`,"GET",undefined,200);
        assert.fail(`The reload lost the open View turn: ${JSON.stringify({after,status:detail.status})}`);
      }
    } else {
      await until(() => browserApi(`${sid}/turns/${openTurn}`,"GET",undefined,200),detail=>detail.status === "cancelled","The reload did not settle the open View turn.");
      assert.deepEqual((await browserApi(requests,"GET",undefined,200)).requests ?? [],[],"A stale input View survived the reload.");
      const refused = await browserApi(`${sid}/views/${open.requests[0].id}/actions`,"POST",{action:"submit",values:{answer:"late"}},404);
      assert.ok(refused.error, JSON.stringify(refused));
      await browserApi(`${sid}/resume-queue`,"POST",undefined,200);
      viewTurn = await submit(viewPrompt);
      first = await until(()=>browserApi(requests,"GET",undefined,200),row=>row.requests?.length,"The runtime did not open an input View after reload.");
    }
    const action = await browserApi(`${sid}/views/${first.requests[0].id}/actions`,"POST",{
      action:"submit",values:{answer:"private fixture answer"},
    },200);
    assert.equal(action.is_accepted,true);
    await wait(viewTurn,"View input received.");
    const snapshot = Buffer.from(await browserApi(`${sid}/snapshot`,"GET",undefined,200,true),"base64");
    assert.equal(snapshot.subarray(0,8).toString(),"VISSNAP\0");
    const restored = await native.json(`/v1/sessions/actions/import?root=${encodeURIComponent(native.workspace)}`,"POST",snapshot,{status:201});
    const dest = `/v1/sessions/${restored.id}`;
    const history = await native.json(dest + "/transcript");
    assert.equal(history.turns.length,shared ? 3 : 4);
    assert.equal(history.turns[2].request,viewPrompt, JSON.stringify(history.turns[2]).slice(0,800));
    assert.doesNotMatch(JSON.stringify(history),/private fixture answer/);
    const filesPath = `${dest}/turns/${history.turns[1].turn_id}/attachments`;
    const {attachments} = await native.json(filesPath);
    assert.equal(attachments[0].filename,"hosted.txt");
    const bytes = await native.request(`${filesPath}/${attachments[0].id}`);
    assert.deepEqual(Buffer.from(await bytes.arrayBuffer()),file);
    const continued = await native.json(dest + "/turns","POST",{request:finalPrompt},{status:202});
    await until(()=>native.json(`${dest}/turns/${continued.turn_id}`),detail=>
      detail.status === "completed" && JSON.stringify(detail.content).includes("Native continuation complete."),"The native turn did not finish.");
    console.log(`${browser.version}: hosted sign-in, relay, native runtime tool, ${shared ? "View across" : "View after"} an unplanned page reload, attachment, snapshot import and native continuation (${Date.now()-sentAt} ms)`);
    return;
  }
  await start({...profile,relay:"/broker/model"});
  await ask();
  await browser.evaluate(`import('/credentials.js').then(m=>m.saveCredential(${JSON.stringify(profile)},${JSON.stringify(directKey)}))`);
  await evaluate(() => { window.hostedDocument = true; });
  await browser.restartWorker();
  await browser.call("Page.reload");
  const reopened = () => evaluate(() => document.readyState === "complete" && !window.hostedDocument).catch(() => false);
  // A portable restart replaces the document before reload. Check the same
  // origin and the absence of the marker left by the old document.
  for (let n = 0; n < 80 && !await reopened(); n++) await sleep(50);
  assert.ok(await reopened(), "Open a new document to unlock the saved key.");
  await browser.evaluate(`(async () => {
    const profile = ${JSON.stringify(profile)};
    const keys = await import('/credentials.js');
    const key = await keys.loadCredential(profile);
    if (!key || await keys.loadCredential({...profile,endpoint:profile.endpoint+'/other'})) throw new Error('Key scope mismatch.');
    await import('/page.js').then(m=>m.start(${JSON.stringify(gatewayKey)},true,{...profile,key}));
    await keys.forgetCredential(profile);
    if (await keys.loadCredential(profile)) throw new Error('Key still saved.');
  })()`);
  await ask();
  assert.deepEqual(echo,{relay:1,direct:1});
  console.log(`${browser.version}: loopback identity, broker session, streamed turn, and wrapped key after reload`);
} catch (error) {
  if (native?.log()) console.error(native.log());
  throw error;
} finally {
  await browser?.close();
  await native?.close();
  for (const server of [host,vendor]) { server.closeAllConnections(); server.close(); }
  await rm(home,{recursive:true,force:true,maxRetries:5});
}
}

if (import.meta.url === pathToFileURL(resolve(process.argv[1])).href) await hosted();
