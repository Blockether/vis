// Test the approved package path at a private origin and profile.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { access, mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { openBrowser } from "./chromium.mjs";
import { listen, serveDemo, serveFull } from "./serve.mjs";
import { hostingPolicy } from "./hosting-policy.mjs";

const hostingDoc = await readFile(new URL("../docs/WEB-HOSTING.md", import.meta.url), "utf8");
assert.ok(hostingDoc.split("\n").includes(`Content-Security-Policy: ${hostingPolicy}`),
  "Update the documented CSP when the trusted bootstrap changes.");

const full = process.argv.includes("--full");
const base = new URL(full ? "../target/web-full/" : "../target/web/", import.meta.url);
const serve = full ? serveFull : serveDemo;
const token = "fixture-runtime-package";
const id = "quartz-fixture";
const entry = "browser/session.mjs";
const tool = {name:"quartz", source_parameter:"source", description:"Evaluate the fixture source."};
const sha = bytes => createHash("sha256").update(bytes).digest("hex");
const wasm = Buffer.from("0061736d010000000105016000017f030201000707010372756e00000a0601040041070b", "hex");

// The entry receives no URL for packaged data. The test target is an ordinary local endpoint.
function toy(origin) {
  onmessage = ({ data: open, ports: [port] }) => {
    if (open?.protocol !== "vis-runtime/1" || !port) return;
    let assets, pending;
    const send = frame => port.postMessage(JSON.stringify(frame) + "\n");
    const fail = frame => send({id:frame.id,error:{code:"fixture-unexpected",message:"Unexpected fixture request."}});
    async function blocked(call) {
      try { await call(); return false; } catch { return true; }
    }
    port.onmessage = async ({ data }) => {
      if (data === null) { port.close(); return; }
      if (!assets && data?.assets) { assets = data.assets; return; }
      const frame = JSON.parse(data);
      if (frame.id === 900 && pending) {
        return frame.value?.attachment_id ? send({id:pending.id,value:{stdout:"host call verified",settled:true}}) : fail(pending);
      }
      let value;
      if (frame.op === "hello" && frame.role === "session" && frame.protocol_version === 1 &&
          Object.keys(assets ?? {}).sort().join() === "browser/payload,core.wasm") {
        value = {protocol_version:1,capabilities:["session_context","browser_tool_attachments","browser_input_views","browser_session_memory"]};
      } else if (frame.op === "bind_data") value = {};
      else if (frame.op === "bind_tools") value = [];
      else if (frame.op === "eval") {
        let stdout;
        if (frame.source === "eval") {
          const payload = new TextDecoder().decode(assets["browser/payload"]);
          const { instance } = await WebAssembly.instantiate(assets["core.wasm"]);
          stdout = `${payload}:${instance.exports.run()}`;
        } else if (frame.source === "isolation") {
          stdout = JSON.stringify({origin:self.origin,
            fetch:await blocked(() => fetch(origin + "/deny", {credentials:"include"})),
            module:await blocked(() => import(origin + "/deny")),
            worker:await blocked(() => new Promise((resolve, reject) => {
              const worker = new Worker(origin + "/deny", {type:"module"});
              worker.onerror = () => { worker.terminate(); reject(new Error("Blocked")); };
              worker.onmessage = () => { worker.terminate(); resolve(); };
            })),
            child:await blocked(() => new Promise((resolve, reject) => {
              const worker = new Worker("data:text/javascript,postMessage(1)", {type:"module"});
              worker.onerror = () => { worker.terminate(); reject(new Error("Blocked")); };
              worker.onmessage = () => { worker.terminate(); resolve(); };
            })),
            indexedDB:await blocked(() => new Promise((resolve, reject) => {
              const open = indexedDB.open("fixture-isolation");
              open.onsuccess = () => { open.result.close(); resolve(); };
              open.onerror = () => reject(open.error);
            })),
            opfs:await blocked(() => navigator.storage.getDirectory()),
            cache:await blocked(() => caches.open("fixture-isolation")),
            cookies:typeof cookieStore === "undefined" || await blocked(() => cookieStore.getAll()),
          });
        } else if (frame.source === "busy") {
          send({event:"output",block:frame.block,stream:"stdout",data:"busy"});
          for (;;) { /* Keep this worker busy until the host stops it. */ }
        } else if (frame.source === "input wait") {
          send({id:901,op:"host_call",call:frame.block,service:"hitl.ask",payload:{title:"Fixture question",
            nodes:[{id:"answer",name:"answer",type:"plaintext",label:"Answer",is_required:true}]}});
          return;
        } else if (frame.source === "host call") {
          pending = frame;
          send({id:900,op:"host_call",call:frame.block,service:"attachments.publish",
            payload:{media_type:"text/plain",filename:"fixture.txt",base64:"Zml4dHVyZQ=="}});
          return;
        } else if (frame.source.startsWith("events")) {
          const count = Number(frame.source.split(" ")[1]);
          for (let n=0;n<count;n++) send({event:"output",block:frame.block,stream:"stdout",data:"fixture"});
          stdout = "event bound";
        } else { fail(frame); return; }
        value = {stdout,settled:true};
      } else { fail(frame); return; }
      send({id:frame.id,value});
    };
  };
}

function ustar(rows) {
  const blocks = [];
  for (const [name, bytes, type = "0"] of rows) {
    const header = Buffer.alloc(512);
    header.write(name);
    header.write("0000644\0",100);
    header.write("0000000\0",108);
    header.write("0000000\0",116);
    header.write(bytes.length.toString(8).padStart(11,"0") + "\0",124);
    header.write("00000000000\0",136);
    header.fill(32,148,156);
    header.write(type,156);
    header.write("ustar\0",257);
    header.write("00",263);
    const sum = header.reduce((sum,n) => sum+n,0);
    header.write(sum.toString(8).padStart(6,"0") + "\0 ",148);
    blocks.push(header, bytes, Buffer.alloc((512 - bytes.length % 512) % 512));
  }
  return Buffer.concat([...blocks,Buffer.alloc(1024)]);
}

const packs = new Map();
const model = "fixture-chat";
let forbidden = 0, modelCalls = 0;
let systemMessages;
const provider = createServer(async (req,res) => {
  res.setHeader("Access-Control-Allow-Origin", "*");
  res.setHeader("Access-Control-Allow-Headers", "authorization,content-type,x-api-key");
  res.setHeader("Access-Control-Allow-Methods", "POST");
  if (req.method === "OPTIONS") { res.writeHead(204).end(); return; }
  if (req.url !== "/v1/chat/completions" || req.method !== "POST") { res.writeHead(404).end(); return; }
  const input = [];
  for await (const chunk of req) input.push(chunk);
  const body = JSON.parse(Buffer.concat(input));
  modelCalls++;
  const reply = (delta, finish_reason) => `data: ${JSON.stringify({model,choices:[{index:0,delta,finish_reason}]})}\n\n`;
  const last = body.messages.findLastIndex(row => row.role === "user");
  const result = body.messages.slice(last + 1).findLast(row => row.role === "tool");
  const busy = body.messages[last]?.content === "Busy fixture.";
  res.writeHead(200,{"content-type":"text/event-stream"});
  if (result) {
    res.write(reply({content:result.content.includes("host call verified") ? "Observed the host call." : "Runtime failed."}, "stop"));
  } else if (body.tools?.[0]?.function.name === tool.name) {
    systemMessages ??= body.messages.filter(row => row.role === "system").map(row => row.content);
    res.write(reply({tool_calls:[{index:0,id:"fixture_call",type:"function",
      function:{name:tool.name,arguments:JSON.stringify({source:busy ? "input wait" : "host call"})}}]}, "tool_calls"));
  } else res.write(reply({content:"No runtime tool."}, "stop"));
  res.write(`data: ${JSON.stringify({model,choices:[],usage:{prompt_tokens:128,completion_tokens:12,total_tokens:140}})}\n\n`);
  res.end("data: [DONE]\n\n");
});
let fixtureProvider;
const server = createServer((req,res) => {
  // The host policy is inherited by the sandboxed srcdoc frame.
  res.setHeader("Content-Security-Policy", hostingPolicy.replace("connect-src 'self'", `connect-src 'self' ${fixtureProvider}`));
  if (req.url === "/fixture.html") {
    res.writeHead(200,{"content-type":"text/html","set-cookie":"fixture=private; HttpOnly; SameSite=Strict"}).end("<!doctype html><title>Package fixture</title><body></body>");
  } else if (packs.has(req.url)) res.writeHead(200,{"content-type":"application/octet-stream"}).end(packs.get(req.url));
  else if (req.url === "/deny") {
    forbidden++;
    res.writeHead(200,{"content-type":"text/javascript","Access-Control-Allow-Origin":"*"}).end('postMessage("unexpected");');
  } else void serve(req,res);
});

const home = await mkdtemp(join(tmpdir(), "vis-package-browser-"));
let browser;
try {
  const origin = `http://127.0.0.1:${await listen(server,0)}`;
  fixtureProvider = `http://127.0.0.1:${await listen(provider,0)}`;
  const endpoint = fixtureProvider + "/v1";
  const script = Buffer.from(`(${toy.toString()})(${JSON.stringify(origin)})`);
  const payload = Buffer.from("verified asset");
  const manifest = {descriptor_version:2,id,version:"1.0.0",display_name:"Quartz fixture",language:"Quartz",
    protocol_version:1,roles:["session"],session:{tool,state:{ephemeral:"No saved state."},
      prompts:{core:"Use the fixture.",capabilities:"Evaluate fixture source."},
      presentation:{context_intro:"Read the Quartz session snapshot:"}},
    browser:{launch:{session:{entry,transport:"message-port"}},requires:["module-worker","sandbox"],
      assets:{[entry]:sha(script),"browser/payload":sha(payload),"core.wasm":sha(wasm)}}};
  function pack(name, descriptor = manifest, rows = [[entry,script],["core.wasm",wasm],["browser/payload",payload]]) {
    const bytes = ustar([["vis-runtime.json",Buffer.from(JSON.stringify(descriptor))],...rows]);
    packs.set(`/packs/${name}`,bytes);
    return sha(bytes);
  }
  const approved = pack("original");
  const changed = pack("changed",{...manifest,display_name:"Changed fixture"});
  const tampered = pack("tampered",manifest,[[entry,script],["core.wasm",wasm],["browser/payload",Buffer.from("changed")]]);
  pack("linked",manifest,[[entry,script],["core.wasm",wasm],["browser/payload",Buffer.alloc(0),"2"]]);
  pack("alias",manifest,[[entry,script],["core.wasm",wasm],["browser/payload",payload],["Browser/Payload",payload]]);
  pack("unlisted",manifest,[[entry,script],["core.wasm",wasm],["browser/payload",payload],["extra",payload]]);
  const unknown = pack("unknown",{...manifest,browser:{...manifest.browser,requires:[...manifest.browser.requires,"unknown-feature"]}});
  const jspi = pack("jspi",{...manifest,browser:{...manifest.browser,requires:[...manifest.browser.requires,"wasm-jspi"]}});
  browser = await openBrowser(home,origin+"/fixture.html");
  const evalPage = code => browser.evaluate(`(async () => { ${code} })()`);
  const helpers = () => evalPage(`
    const { inspectRuntimePackage, launchRuntimePackage } = await import('/runtime-package.js');
    const { runtimeWorkerLease } = await import('/runtime-socket.js');
    const { start } = await import('/page.js');
    window.getPack = name => fetch('/packs/' + name).then(r => r.blob());
    window.inspect = async name => inspectRuntimePackage(await getPack(name));
    window.launch = async (name,digest,options) => launchRuntimePackage(await getPack(name),digest,options);
    window.tryLaunch = async (...args) => {
      try { (await launch(...args)).close(); return 'available'; }
      catch (error) { return [error.code,error.feature ?? null]; }
    };
    window.tryInspect = name => inspect(name).then(() => 'accepted', error => error.code);
    window.profile = async (name,digest) => {
      window.packageHost?.close();
      window.packageHost = await launch(name,digest);
      const {port1: control, port2: gateway} = new MessageChannel();
      const host = packageHost;
      window.packageLeases = 0;
      control.onmessage = ({ data, ports: [lifetime] }) => {
        const {port1: monitor, port2: lease} = new MessageChannel();
        packageLeases++;
        lifetime.onmessage = event => monitor.postMessage(event.data);
        monitor.onmessage = event => {
          lifetime.postMessage(event.data, event.ports);
          if (event.data === null) {
            packageLeases--;
            lifetime.close();
            monitor.close();
          }
        };
        host.port.postMessage(data, [lease]);
      };
      await start(${JSON.stringify(token)},true,{id:'fixture',style:'chat',key:'fixture',
        model:${JSON.stringify(model)},endpoint:${JSON.stringify(endpoint)},runtime:packageHost.runtime},gateway);
    };
    window.call = async (path, method, data) => {
      const response = await fetch(path,{method,signal:AbortSignal.timeout(10000),
        headers:{authorization:${JSON.stringify("Bearer " + token)},'x-vis-protocol':'24','content-type':'application/json'},
        body:data === undefined ? undefined : JSON.stringify(data)});
      return [response.status,response.status === 204 ? null : await response.json()];
    };
    window.events = async (digest,count) => {
      const launched = await launch('original',digest);
      const [request, close] = runtimeWorkerLease(launched.port,true)();
      try {
        const frame = (value) => JSON.stringify(value) + '\\n';
        await request(frame({id:1,op:'hello',protocol_version:1,role:'session'}));
        return JSON.parse(await request(frame({id:2,op:'eval',block:'test',source:'events '+count}))).value.stdout;
      } catch { return 'closed'; }
      finally { close(); launched.close(); }
    };
    window.lifecycle = async (digest,reason) => {
      const launched = await launch('original',digest,{deadlineMs:reason === 'deadline' ? 1000 : 10000});
      const {port1:life,port2:stop} = new MessageChannel();
      let busy = false, channel;
      const result = await new Promise(resolve => {
        const timeout = setTimeout(() => resolve('timeout'),5000);
        life.onmessage = ({data,ports:[wire]}) => {
          if (data === null) { clearTimeout(timeout); resolve(busy ? 'terminated' : 'early exit'); return; }
          channel = wire;
          wire.onmessage = ({data}) => {
            if (JSON.parse(data).event !== 'output') return;
            busy = true;
            if (reason === 'close') launched.close();
            if (reason === 'cancel') {
              wire.postMessage(JSON.stringify({id:2,op:'cancel',call:'busy'})+'\\n');
              life.postMessage(null);
            }
          };
          wire.postMessage(JSON.stringify({id:1,op:'eval',block:'busy',source:'busy'})+'\\n');
        };
        launched.port.postMessage({type:'vis-runtime-open',protocol:'vis-runtime/1'},[stop]);
      });
      channel?.close(); life.close(); launched.close();
      return result;
    };
  `);
  await helpers();
  const evaluate = (fn,...args) => evalPage(`return ${fn}(${args.map(arg => JSON.stringify(arg)).join(",")});`);
  const review = await evaluate("inspect","original");
  assert.deepEqual(review,{digest:approved,descriptor:manifest});
  for (const name of ["tampered","linked","alias","unlisted"]) assert.equal(await evaluate("tryInspect",name),"invalid-runtime-package",name);
  assert.deepEqual(await evaluate("tryLaunch","changed",approved),["runtime-package-unapproved",null]);
  assert.deepEqual(await evaluate("tryLaunch","tampered",tampered),["invalid-runtime-package",null]);
  assert.deepEqual(await evaluate("tryLaunch","original",approved,{role:"extension"}),["runtime-unavailable","extension"]);
  assert.deepEqual(await evaluate("tryLaunch","unknown",unknown),["runtime-unavailable","unknown-feature"]);
  const capability = await evaluate("tryLaunch","jspi",jspi);
  if (capability !== "available") assert.deepEqual(capability,["runtime-unavailable","wasm-jspi"]);
  for (const reason of ["cancel","close","deadline"]) assert.equal(await evaluate("lifecycle",approved,reason),"terminated",reason);
  assert.equal(await evaluate("events",approved,64),"event bound");
  assert.equal(await evaluate("events",approved,65),"closed");

  await evaluate("profile","original",approved);
  const [catalog,listing] = await evaluate("call","/v1/runtimes","GET");
  assert.equal(catalog,200);
  assert.deepEqual(listing.runtimes,[{id,display_name:"Quartz fixture",language:"Quartz",version:"1.0.0",
    guest_protocol:1,tool_name:tool.name,persistence:"ephemeral",available:true}]);
  const [created,session] = await evaluate("call","/v1/sessions","POST",{runtime_id:id});
  assert.equal(created,201,JSON.stringify(session));
  const root = `/v1/sessions/${session.id}`;
  assert.deepEqual(await evaluate("call",root+"/run","POST",{code:"eval"}),[200,{result:"verified asset:7",is_error:false}]);
  const [status, isolated] = await evaluate("call",root+"/run","POST",{code:"isolation"});
  assert.equal(status,200,JSON.stringify(isolated));
  assert.deepEqual(JSON.parse(isolated.result),{origin:"null",fetch:true,module:true,worker:true,child:true,indexedDB:true,opfs:true,cache:true,cookies:true});
  assert.equal(forbidden,0,"The isolated worker contacted the test server.");
  const terminal = (turn, sid = session.id) => evalPage(`
    const response = await fetch('/v1/events?sids=${sid}&replay=full',{signal:AbortSignal.timeout(15000),
      headers:{authorization:${JSON.stringify("Bearer " + token)},'x-vis-protocol':'24',accept:'text/event-stream'}});
    const reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
    let buffer = '';
    try {
      for (;;) {
        const {value,done} = await reader.read();
        if (done) throw new Error('No terminal turn event.');
        buffer += value;
        let at;
        while ((at=buffer.indexOf('\\n\\n'))>=0) {
          const message = buffer.slice(0,at).split('\\n').find(line=>line.startsWith('data: '));
          buffer = buffer.slice(at+2);
          if (!message) continue;
          const event = JSON.parse(message.slice(6));
          if (event.turn_id === ${JSON.stringify(turn.turn_id)} && ['turn.completed','turn.failed','turn.cancelled'].includes(event.type)) return [event.type,message];
        }
      }
    } finally { await reader.cancel(); }
  `);
  async function submit(request) {
    const [accepted,turn] = await evaluate("call",root+"/turns","POST",{request});
    assert.equal(accepted,202,JSON.stringify(turn));
    return turn;
  }
  const [eventType,eventText] = await terminal(await submit("Run the host call."));
  assert.equal(eventType,"turn.completed",eventText);
  assert.match(eventText,/Observed the host call/);
  assert.ok(modelCalls >= 2);
  assert.match(systemMessages[0], /^;; -- SYSTEM-PROMPT --\nYou are Vis\.\n\n## Decide/);
  assert.match(systemMessages[0], /\n\nUse the fixture\.\n$/);
  assert.match(systemMessages[1], /^;; -- TURN-SYSTEM-CONTEXT --\n;; -- SANDBOX-SHIMS --\nEvaluate fixture source\.\n$/);
  const [contextStatus, context] = await evaluate("call",root + "/context", "GET");
  assert.equal(contextStatus, 200, JSON.stringify(context));
  assert.equal(context.session_access, undefined, "The browser does not prove a native jail.");
  const [, snapshot] = /^Read the Quartz session snapshot:\n```json\n([^\n]+)\n```$/.exec(systemMessages[2]);
  const bound = JSON.parse(snapshot);
  assert.deepEqual(bound.env, context.session_env);
  assert.equal(bound.agent.role, context.session_agent.role);
  assert.equal(bound.agent.interactive, context.session_agent.interactive);
  assert.equal(bound.workspace.vcs_kind, context.session_workspace.vcs_kind);
  const haveTokens = await access(new URL("tokenizer/o200k_base.tiktoken", base))
    .then(() => true, () => false);
  if (process.env.VIS_BROWSER_REQUIRE_TOKENIZER === "1") assert.ok(haveTokens, "Stage the prompt vocabulary.");
  if (haveTokens) {
    const [status, inspected] = await evaluate("call", root + "/prompt", "GET");
    assert.equal(status, 200, JSON.stringify(inspected));
    assert.deepEqual(inspected.messages.map(row => row.digest),
      systemMessages.map(text => sha(text).slice(0, 16)));
    assert.deepEqual(inspected.messages.flatMap(row => row.parts.map(part => part.label)),
      ["Agent name", "Common rules", "Runtime rules", "Sandbox and " + inspected.runtime.display_name + " runtime",
        "Session and environment context"]);
  }

  const [usageStatus, {usage}] = await evaluate("call",root + "/usage", "GET");
  assert.equal(usageStatus, 200, JSON.stringify(usage));
  assert.equal(usage.health.last_request_tokens, 128);
  const labels = usage.health.breakdown.map(row => row.label);
  assert.deepEqual(labels.slice(0, 3), ["Agent name", "Common rules", "Runtime rules"]);
  assert.ok(labels.includes("Session and environment context"));
  assert.ok(labels.includes("Tool declarations"));

  const pending = await submit("Busy fixture.");
  let input;
  for (let n=0;n<100 && !input;n++) {
    const [, views] = await evaluate("call", root+"/views/input", "GET");
    input = views.requests?.[0];
    if (!input) await sleep(50);
  }
  assert.ok(input,"The package worker did not open an input View.");
  assert.equal((await evaluate("call",root+`/turns/${pending.turn_id}/cancel`,"POST"))[0],202);
  assert.equal((await terminal(pending))[0],"turn.cancelled");

  for (const [request, expected] of [["Run the host call.", "idle"], ["Busy fixture.", "active"]]) {
    const [status, disposable] = await evaluate("call", "/v1/sessions", "POST", {runtime_id:id});
    assert.equal(status, 201);
    const path = `/v1/sessions/${disposable.id}`;
    const baseline = await evalPage("return packageLeases;");
    const [accepted, turn] = await evaluate("call", path + "/turns", "POST", {request});
    assert.equal(accepted, 202);
    if (expected === "idle") assert.equal((await terminal(turn, disposable.id))[0], "turn.completed");
    else for (let n=0;n<100;n++) {
      const [, view] = await evaluate("call", path + "/views/input", "GET");
      if (view.requests?.length) break;
      assert.notEqual(n, 99, "No input View before deletion.");
      await sleep(50);
    }
    assert.equal(await evalPage("return packageLeases;"), baseline + 1, `No ${expected} package lease.`);
    assert.equal((await evaluate("call", path, "DELETE"))[0], 204);
    for (let n=0;n<100;n++) {
      if (await evalPage("return packageLeases;") === baseline) break;
      assert.notEqual(n, 99, `The ${expected} interpreter stayed open.`);
      await sleep(50);
    }
  }

  await browser.restartWorker();
  await helpers();
  await evaluate("profile","changed",changed);
  for (const [path,method,body] of [["/run","POST",{code:"eval"}],["/prompt","GET"]]) {
    const [status,reply] = await evaluate("call",root+path,method,body);
    assert.equal(status,409,JSON.stringify(reply));
    assert.equal(reply.error.type,"runtime-package-unavailable");
  }
  const [otherType,otherText] = await terminal(await submit("Read the saved session."));
  assert.equal(otherType,"turn.completed",otherText);
  assert.match(otherText,/No runtime tool/);
  console.log(`${browser.version}: ${full ? "vis" : "vis-micro"}: verified v2 package, session eval and host call, event limits, cancel, close, deadline, tamper, isolation and pin; JSPI ${JSON.stringify(capability)}`);
} finally {
  await browser?.close();
  provider.closeAllConnections();
  provider.close();
  server.closeAllConnections();
  server.close();
  await rm(home,{recursive:true,force:true,maxRetries:5});
}
