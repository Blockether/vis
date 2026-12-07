// Run public requests through the real Service Worker. The vendor is loopback only.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer, request as upstreamRequest } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { Readable } from "node:stream";
import { setTimeout as sleep } from "node:timers/promises";
import { addRuntimeFixture } from "./runtime-fixture.mjs";
import { openBrowser } from "./chromium.mjs";
import { listen, serveDemo } from "./serve.mjs";

const token = "browser-turn-fixture";
const model = "golden-chat";
const png = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+aBr8AAAAASUVORK5CYII=";
const serve = process.argv[2] === "--serve";
const descriptor = { name:"remote_eval",source_parameter:"source",description:"Run the configured session tool." };
const paths = new Map([
  ["/v1/chat/completions", "chat"], ["/v1/responses", "responses"],
  ["/v1/messages", "messages"], ["/v1/models/golden-chat:streamGenerateContent?alt=sse", "gemini"],
  ["/v1/v1internal:generateContent", "cloud-code"],
]);
let origin, browser, peerStart, modelSystem;
let demoRequests = 0, providerRequests = 0;
const demoKey = "fixture-provider-key";
const brokerCalls = [];
let upstreamBrokerCalls = 0;
const parkCalls = new Map();
const brokerCookie = "vis_fixture_session=browser";
const brokerKey = "fixture-server-key";
async function brokerControl(req,res) {
  assert.equal(req.method,"POST");
  assert.equal(req.headers.authorization,undefined);
  assert.equal(req.headers["x-api-key"],undefined);
  const chunks = [];
  for await (const chunk of req) chunks.push(chunk);
  const input = JSON.parse(Buffer.concat(chunks).toString());
  let value;
  if (req.headers["x-vis-browser-capability"] === "provider-auth") {
    assert.equal(input.provider_id,"fixture");
    if (input.op === "start") value = {flow_id:"fixture-login",provider_id:"fixture",kind:"pkce",expires_at:Date.now()+60000};
    else if (input.op === "complete" || input.op === "poll") {
      assert.equal(input.flow_id,"fixture-login");
      if (input.op === "complete") assert.equal(input.input,"loopback-scripted-callback");
      value = {status:"authenticated",internal:"not-public"};
    } else throw new Error("Unexpected provider sign-in step.");
  } else if (req.headers["x-vis-browser-capability"] === "provider-metadata") {
    assert.deepEqual(Object.keys(input).sort(),["op","provider_id"]);
    assert.equal(input.provider_id,"openrouter");
    if (input.op === "models") value = {status:200,body:{data:[{id:"fixture/discovered",api_key:"never-public"}]}};
    else if (input.op === "limits") value = {status:200,body:{data:{limit:10,usage:4,key:"never-public"}}};
    else throw new Error("Unexpected metadata operation.");
  } else if (req.headers["x-vis-browser-capability"] === "extensions") {
    if (input.op === "commands") {
      assert.equal(input.input.channel,"web");
      assert.ok(input.session_id);
      value = {commands:[{name:"/fixture",doc:"Read the extension fixture."}]};
    } else if (input.op === "reload") {
      assert.ok(input.workspace === null || input.workspace === "/browser");
      value = {loaded:1,failed:0,scopes:[]};
    } else throw new Error("Unexpected extension operation.");
  } else {
    assert.equal(req.headers["x-vis-browser-capability"],"mcp");
    assert.equal(input.server,"fixture-mcp");
    assert.equal(input.url,undefined);
    assert.equal(input.scope,"global");
    const tools = [{name:"lookup",description:"Read the fixture"}];
    if (input.op === "connect") value = {connection:"fixture-connection",tools};
    else {
      assert.equal(input.connection,"fixture-connection");
      assert.equal(input.request.method,"tools/list");
      value = {jsonrpc:"2.0",id:input.request.id,result:{tools}};
    }
  }
  res.writeHead(200,{"content-type":"application/json"}).end(JSON.stringify(value));
}
const accepted = new Map();
const childGate = Promise.withResolvers();
const leaderGate = Promise.withResolvers();
let childWaiting = false, leaderWaiting = false;
let budgetRequests = 0, remoteGoalRequests = 0;
function frame(res, value) { res.write(`data: ${JSON.stringify(value)}\n\n`); }
let titleRequests = 0;
const titleCall = raw => raw.includes("You generate short chat/session titles.");
function titleReply(res, style) {
  const text = JSON.stringify({title:"Fixture title"});
  if (style === "cloud-code") {
    res.writeHead(200,{"content-type":"application/json"}).end(JSON.stringify({response:
      {candidates:[{content:{parts:[{text}]},finishReason:"STOP"}]}}));
    return;
  }
  res.writeHead(200,{"content-type":"text/event-stream"});
  if (style === "chat") {
    frame(res,{model,choices:[{index:0,delta:{content:text},finish_reason:"stop"}]});
    res.end("data: [DONE]\n\n");
  } else if (style === "responses") {
    frame(res,{type:"response.completed",response:{id:"resp_title",status:"completed",model,
      output:[{type:"message",role:"assistant",content:[{type:"output_text",text}]}]}});
    res.end();
  } else if (style === "messages") {
    frame(res,{type:"message_start",message:{id:"m_title",model,usage:{input_tokens:1}}});
    frame(res,{type:"content_block_start",index:0,content_block:{type:"text",text}});
    frame(res,{type:"content_block_stop",index:0});
    frame(res,{type:"message_delta",delta:{stop_reason:"end_turn"},usage:{output_tokens:1}});
    frame(res,{type:"message_stop"});
    res.end();
  } else {
    frame(res,{candidates:[{content:{role:"model",parts:[{text}]},finishReason:"STOP"}]});
    res.end();
  }
}
async function reply(req, res, path) {
  const style = paths.get(path);
  if (!style || req.method !== "POST") { res.writeHead(404).end(); return; }
  const chunks = [];
  for await (const chunk of req) chunks.push(chunk);
  const raw = Buffer.concat(chunks);
  const body = JSON.parse(raw.toString());
  // A background session-title call is not a turn request: answer it alone.
  if (titleCall(raw)) { titleRequests++; titleReply(res, style); return; }
  providerRequests++;
  assert.ok(body.input ?? body.messages ?? body.contents ?? body.request?.contents);
  const lastUser = style === "chat" ? body.messages.findLastIndex(message => message.role === "user") : -1;
  const prompt = JSON.stringify(lastUser === -1 ? body : body.messages[lastUser]);
  if (prompt.includes("Demo profile")) {
    assert.equal(req.headers.authorization, `Bearer ${demoKey}`);
    demoRequests++;
  }
  const text = "Reply from " + style;
  const parked = ["same", "changed"].find(scope => prompt.includes(`Browser park ${scope}.`));
  if (parked) {
    const count = (parkCalls.get(parked) ?? 0) + 1;
    parkCalls.set(parked, count);
    if (count === 1) {
      res.writeHead(200,{"content-type":"text/event-stream"});
      res.flushHeaders();
      return;
    }
  }
  const held = ["cancel", "restart"].find(kind => prompt.includes(`hold fixture ${kind}`));
  if (held) {
    const marker = `${style}:${held}`;
    accepted.set(marker,false);
    res.once("close",()=>accepted.set(marker,true));
    if (style !== "cloud-code") {
      res.writeHead(200,{"content-type":"text/event-stream"});
      res.flushHeaders();
    }
    return;
  }
  if (style === "cloud-code") {
    assert.equal(body.project, "fixture-project");
    const result = { candidates:[{ content:{ parts:[{ text }] }, finishReason:"STOP" }] };
    res.writeHead(200,{"content-type":"application/json"}).end(JSON.stringify({ response:result }));
    return;
  }
  res.writeHead(200,{"content-type":"text/event-stream"});
  if (style === "chat") {
    modelSystem = body.messages.filter(message => message.role === "system").map(message => message.content);
    assert.match(modelSystem[0], /^;; -- SYSTEM-PROMPT --\nYou are Vis\./);
    const context = modelSystem.find(text => text.startsWith("Read-only session snapshot:"));
    assert.match(context ?? "", /"host":\{"type":"browser"\}/);
    frame(res,{model,choices:[{index:0,delta:{role:"assistant"}}]});
    const child = body.messages.some(message => message.role === "user" &&
      typeof message.content === "string" && message.content.startsWith("Delegated task #"));
    const leader = body.messages.some(message => message.role === "user" && message.content === "Browser Council leader.");
    const budgetGoal = body.messages.some(message => message.content === "/goal --budget 2 Browser budget fixture.");
    const remoteGoal = body.messages.some(message => message.content === "/goal --budget 4 Browser completion fixture.");
    if (budgetGoal) {
      assert.match(body.messages[lastUser]?.content ?? "", /"goal_status":"active"/);
      budgetRequests++;
    }
    if (remoteGoal) {
      remoteGoalRequests++;
      if (!body.messages.some(message => message.role === "tool")) {
        assert.match(body.messages[lastUser]?.content ?? "", /"goal_status":"active"/);
        assert.equal(body.tools[0].function.name,"remote_eval");
        frame(res,{model,choices:[{index:0,delta:{tool_calls:[{index:0,id:"goal_fixture",type:"function",
          function:{name:"remote_eval",arguments:JSON.stringify({source:"complete browser goal"})}}]},finish_reason:"tool_calls"}]});
        res.end("data: [DONE]\n\n");
        return;
      }
      assert.doesNotMatch(body.messages[lastUser]?.content ?? "", /"goal_status":"active"/);
    }
    if (body.tools?.length && (child || leader)) {
      const history = body.messages.filter(message => message.role === "tool");
      const stop = text => frame(res,{model,choices:[{index:0,delta:{content:text},finish_reason:"stop"}]});
      if (!history.length) {
        if (child) {
          childWaiting = true;
          await childGate.promise;
        }
        const source = child ? "report browser child" : "spawn browser child";
        frame(res,{model,choices:[{index:0,delta:{tool_calls:[{index:0,id:"team_fixture",type:"function",
          function:{name:"remote_eval",arguments:JSON.stringify({source})}}]},finish_reason:"tool_calls"}]});
      } else if (child) {
        stop("Browser child finished.");
      } else if (body.messages.some(message => message.role === "user" &&
        typeof message.content === "string" && message.content.includes("A subagent is still active"))) {
        leaderWaiting = true;
        await leaderGate.promise;
        stop("Browser leader checked the child.");
      } else stop("A premature final answer.");
      res.end("data: [DONE]\n\n");
      return;
    }
    if (prompt.includes("Steer the active browser turn.")) {
      assert.ok(body.messages.some(row=>row.role==="tool" && /Scripted runtime output/.test(row.content)));
      frame(res,{model,choices:[{index:0,delta:{content:"The active turn received the queued message."},finish_reason:"stop"}]});
      res.end("data: [DONE]\n\n");
      return;
    }
    if (body.tools?.length && prompt.includes("Run the runtime fixture")) {
      const history = body.messages.slice(lastUser+1).filter(message => message.role === "tool" || /runtime unavailable/.test(message.content));
      if (!history.length) {
        const source = prompt.includes("hold fixture runtime") ? "hold fixture runtime"
          : prompt.includes("flood fixture output") ? "flood fixture output"
            : prompt.includes("ask for fixture input") ? "open fixture input" : "return fixture value";
        assert.equal(body.tools[0].function.name,"remote_eval");
        frame(res,{model,choices:[{index:0,delta:{tool_calls:[{index:0,id:"fixture_call",type:"function",
          function:{name:"remote_eval",arguments:JSON.stringify({source})}}]},finish_reason:"tool_calls"}]});
      } else {
        const output = history.at(-1).content;
        const result = /Scripted runtime output/.test(output) ? "Runtime result observed" : "Runtime unavailable observed";
        assert.match(output,/Scripted runtime output|runtime unavailable/);
        frame(res,{model,choices:[{index:0,delta:{content:result},finish_reason:"stop"}]});
      }
      res.end("data: [DONE]\n\n");
      return;
    }
    frame(res,{model,choices:[{index:0,delta:{content:text},finish_reason:"stop"}]});
    frame(res,{model,choices:[],usage:{prompt_tokens:12,completion_tokens:3,prompt_tokens_details:{cached_tokens:2}}});
    res.end("data: [DONE]\n\n");
  } else if (style === "responses") {
    const output = prompt.includes("Make the fixture image")
      ? [{type:"image_generation_call",id:"ig_fixture",result:png}]
      : [{type:"message",role:"assistant",content:[{type:"output_text",text}]}];
    frame(res,{type:"response.completed",response:{id:"resp_fixture",status:"completed",model,output}});
    res.end();
  } else if (style === "messages") {
    frame(res,{type:"message_start",message:{id:"m_fixture",model,usage:{input_tokens:1}}});
    frame(res,{type:"content_block_start",index:0,content_block:{type:"text",text}});
    frame(res,{type:"content_block_stop",index:0});
    if (prompt.includes("Use the serving model fallback.")) {
      frame(res,{type:"content_block_start",index:1,content_block:{type:"fallback",
        from:{model},to:{model:"fixture-served"},trigger:{category:"test-policy"}}});
      frame(res,{type:"content_block_stop",index:1});
    }
    frame(res,{type:"message_delta",delta:{stop_reason:"end_turn"},usage:{output_tokens:1}});
    frame(res,{type:"message_stop"});
    res.end();
  } else {
    frame(res,{candidates:[{content:{role:"model",parts:[{text}]},finishReason:"STOP"}]});
    res.end();
  }
}
const vendor = createServer((req,res) => {
  if (req.headers.origin === origin) {
    res.setHeader("Access-Control-Allow-Origin",origin);
    res.setHeader("Access-Control-Allow-Headers","authorization,content-type,anthropic-version,anthropic-beta,x-api-key,x-goog-api-key");
    res.setHeader("Access-Control-Allow-Methods","POST");
  }
  if (req.method === "OPTIONS") { res.writeHead(204).end(); return; }
  if (req.headers.authorization === `Bearer ${brokerKey}`) {
    assert.equal(req.headers.cookie, undefined);
    assert.equal(req.headers["x-vis-provider-path"], undefined);
    upstreamBrokerCalls++;
  }
  reply(req,res,req.url).catch(error => { console.error(error); res.destroy(error); });
});
function workerRuntime() {
  self.onmessage = ({ data, ports:[port] }) => {
    if (data.type !== "vis-runtime-open" || data.protocol !== "vis-runtime/1" || !port) return;
    let bound = false, evalRequest, stage = 0;
    const send = frame => port.postMessage(JSON.stringify(frame));
    const output = {media_type:"text/plain",filename:"worker-result.txt",base64:"V29ya2VyIGZpeHR1cmUgYnl0ZXMu"};
    port.onmessage = ({ data }) => {
      if (data === null) { port.close(); return; }
      const frame = JSON.parse(data);
      if (evalRequest && frame.id === 900 + stage) {
        if (stage === 1 && frame.error?.code === "host-service-unavailable") {
          stage = 2;
          send({id:902,op:"host_call",call:evalRequest.block,service:"attachments.publish",payload:{...output,filename:"../unsafe"}});
        } else if (stage === 2 && frame.error?.code === "invalid-attachment") {
          stage = 3;
          send({id:903,op:"host_call",call:evalRequest.block,service:"attachments.publish",payload:output});
        } else if (stage === 3 && frame.value?.attachment_id && !frame.value.base64) {
          send({id:evalRequest.id,value:{stdout:"Scripted runtime output",settled:true}});
          evalRequest = undefined;
        } else {
          send({id:evalRequest.id,error:{code:"fixture-unexpected",message:"Unexpected attachment receipt."}});
        }
        return;
      }
      let value;
      if (frame.op === "hello" && frame.role === "session" && frame.protocol_version === 1) {
        value = {protocol_version:1,capabilities:["session_context","browser_tool_attachments"]};
      } else if (frame.op === "bind_data" && frame.slots.session_context.session.env.host.type === "browser" &&
          !frame.slots.session_context.filesystem_roots.length) {
        bound = true;
        value = {};
      } else if (frame.op === "bind_tools" && !frame.add.length && !frame.remove.length) {
        value = [];
      } else if (frame.op === "eval" && bound && frame.source === "hold fixture runtime") {
        self.postMessage("fixture-running");
        for (;;) { /* Keep this lease busy until the host terminates the worker. */ }
      } else if (frame.op === "eval" && bound && frame.source === "flood fixture output") {
        for (let i=0;i<65;i++) send({event:"output",block:frame.block,stream:"stdout",data:"fixture"});
        send({id:frame.id,value:{stdout:"Scripted runtime output",settled:true}});
        return;
      } else if (frame.op === "eval" && bound && frame.source === "return fixture value") {
        evalRequest = frame;
        stage = 1;
        send({event:"output",block:frame.block,stream:"stdout",data:"streamed fixture"});
        send({id:901,op:"host_call",call:"wrong-block",service:"attachments.publish",payload:output});
        return;
      } else {
        port.postMessage(JSON.stringify({id:frame.id,error:{code:"fixture-unexpected",message:"Unexpected Worker request."}}));
        return;
      }
      port.postMessage(JSON.stringify({id:frame.id,value}));
    };
  };
}
const configSource = await readFile(new URL("../target/web/config.js", import.meta.url), "utf8");
const server = createServer((req,res) => {
  if (req.url === "/config.js" && req.method === "GET") {
    const profile = { id:"fixture", model, endpoint:"https://fixture.invalid/v1", style:"chat", relay:"/broker/fixture",
      runtime:{tool:descriptor,url:origin.replace("http:", "ws:") + "/runtime"} };
    res.writeHead(200,{"content-type":"text/javascript","cache-control":"no-store"})
      .end(configSource +
        `\nexport function chatProfile() { return ${JSON.stringify(profile)}; }\n`);
  } else if (!serve && req.url === "/fixture/runtime-worker.js" && req.method === "GET") {
    res.writeHead(200,{"content-type":"text/javascript","cache-control":"no-store"})
      .end(`(${workerRuntime.toString()})()`);
  } else if (!serve && req.url === "/fixture/broker-session" && req.method === "POST") {
    // The portable worker driver can close the full browser process.
    res.writeHead(204,{"set-cookie":`${brokerCookie}; HttpOnly; SameSite=Strict; Path=/broker; Max-Age=600`}).end();
  } else if (!serve && req.url === "/broker/fixture" &&
      (req.headers.origin !== origin || !req.headers.cookie?.split(/;\s*/).includes(brokerCookie))) {
    res.writeHead(401).end();
  } else if (req.url === "/broker/fixture" && req.headers["x-vis-browser-capability"]) {
    brokerControl(req,res).catch(error => res.destroy(error));
  } else if (req.url === "/broker/fixture" && req.headers["x-vis-provider-path"] === "/v1/chat/completions") {
    brokerRelay(req,res).catch(error => res.destroy(error));
  } else serveDemo(req,res);
});
async function brokerRelay(req, res) {
  const chunks = [];
  for await (const chunk of req) chunks.push(chunk);
  const raw = Buffer.concat(chunks);
  if (titleCall(raw)) { titleRequests++; titleReply(res, "chat"); return; }
  {
    const sentKey = Boolean(req.headers.authorization || req.headers["x-api-key"]);
    brokerCalls.push(sentKey);
    if (sentKey) { res.writeHead(400).end(); return; }
    if (serve) {
      const replay = Object.assign(Readable.from([raw]),{method:req.method,headers:req.headers});
      await reply(replay,res,"/v1/chat/completions");
      return;
    }
    const upstream = upstreamRequest(`${peerStart}/v1/chat/completions`, {method:"POST", headers:{
      authorization:`Bearer ${brokerKey}`, "content-type":"application/json",
    }}, response => {
      res.writeHead(response.statusCode, {"content-type":response.headers["content-type"]});
      response.pipe(res);
    });
    upstream.on("error", error => res.destroy(error));
    res.on("close", () => upstream.destroy());
    upstream.end(raw);
  }
}
const remote = addRuntimeFixture(server, () => origin);
async function start(style, relay = undefined, runtime = undefined, extensions = false, resumeScope = undefined, options = {}) {
  const pricing = {input:5,output:15,cache_read:1};
  const config = {id:"fixture",endpoint:`${peerStart}/v1`,style,model,key:"loopback-fixture",project:"fixture-project",relay,runtime,extensions,pricing,resumeScope,...options.profile};
  await browser.evaluate(`(async () => {
    const workerMode = ${Boolean(options.worker)};
    let control;
    if (workerMode) {
      window.fixtureRuntime?.close();
      if (!window.fixtureWorkers) {
        window.fixtureWorkers = [];
        window.Worker = class extends window.Worker {
          constructor(url, options) {
            super(url, options);
            if (new URL(url, location.href).pathname !== '/fixture/runtime-worker.js') return;
            this.record = {type:options?.type};
            window.fixtureWorkers.push(this.record);
            this.addEventListener('message', ({ data }) => {
              if (data === 'fixture-running') this.record.running = true;
            });
          }
          terminate() {
            if (this.record) this.record.terminated = true;
            super.terminate();
          }
        };
      }
      const { localRuntime } = await import('/local-runtime.js');
      window.fixtureRuntime = localRuntime('/fixture/runtime-worker.js', ${options.workerDeadline ?? 300000});
      control = window.fixtureRuntime.port;
    }
    await import('/page.js').then(m => m.start(${JSON.stringify(token)}, true, ${JSON.stringify(config)}, control));
    const headers = { authorization: 'Bearer ${token}', 'x-vis-protocol':'24' };
    window.call = (path, method, data, extra = {}) => fetch(path,{method,signal:AbortSignal.timeout(10000),
      headers:{...headers,...(data === undefined ? {} : {'content-type':'application/json'}),...extra},
      body:data === undefined ? undefined : JSON.stringify(data)});
  })()`);
}
async function gateway(path, method = "GET", body) {
  return browser.evaluate(`call(${JSON.stringify(path)},${JSON.stringify(method)},${JSON.stringify(body)}).then(async r=>[r.status,await r.json()])`);
}
async function session() {
  const [status,data] = await gateway("/v1/sessions","POST",{title:"Browser fixture"});
  assert.equal(status,201,JSON.stringify(data));
  return data.id;
}
async function turn(sid, request, status) {
  const [code,data] = await gateway(`/v1/sessions/${sid}/turns`,"POST",{request});
  if (status !== undefined) assert.equal(code,status,JSON.stringify(data));
  else assert.ok(code===200 || code===201 || code===202,JSON.stringify(data));
  assert.ok(data.turn_id);
  return data.turn_id;
}
async function event(sid, tid, types, last = "0") {
  return browser.evaluate(`(async () => {
    const response = await call('/v1/events?sids=${sid}&replay=full','GET',undefined,
      {accept:'text/event-stream','last-event-id':${JSON.stringify(last)}});
    if (!response.ok) throw new Error(await response.text());
    const reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
    let buffer = '';
    try {
      for (;;) {
        const {value,done} = await reader.read();
        if (done) throw new Error('No matching turn event.');
        buffer += value;
        let at;
        while ((at=buffer.indexOf('\\n\\n')) >= 0) {
          const lines = buffer.slice(0,at).split('\\n');
          buffer=buffer.slice(at+2);
          const data = lines.find(line=>line.startsWith('data: '));
          if (!data) continue;
          const evt = JSON.parse(data.slice(6));
          if (evt.turn_id === ${JSON.stringify(tid)} && ${JSON.stringify(types)}.includes(evt.type)) {
            return [lines.find(line=>line.startsWith('id: '))?.slice(4),evt];
          }
        }
      }
    } finally { await reader.cancel(); reader.releaseLock(); }
  })()`);
}
const terminal = ["turn.completed","turn.failed","turn.cancelled"];
async function waitFor(test, label) {
  for (let i=0;i<100;i++) {
    if (test()) return;
    await sleep(50);
  }
  throw new Error(label);
}
async function workerLoss(runtime) {
  const runtimeAt = remote.calls.length;
  await start("chat",undefined,runtime);
  const crashedSid = await session();
  const crashedTid = await turn(crashedSid,"Run the runtime fixture hold fixture runtime.");
  await waitFor(()=>remote.calls.slice(runtimeAt).some(([,call])=>call.source==="hold fixture runtime"),"The runtime did not receive eval before restart.");
  const journal = `/v1/sessions/${crashedSid}/events-since?cursor=0&replay=full`;
  const [, beforeCrash] = await gateway(journal);
  assert.ok(beforeCrash.events.some(row=>row.turn_id===crashedTid && row.type==="turn.started"));
  assert.ok(!beforeCrash.events.some(row=>row.turn_id===crashedTid && terminal.includes(row.type)));
  let firstTerminal;
  for (let generation = 0; generation < 2; generation++) {
    await browser.restartWorker();
    await start("chat",undefined,runtime);
    const [journalStatus, replay] = await gateway(journal);
    assert.equal(journalStatus,200,JSON.stringify(replay));
    assert.deepEqual(replay.events.slice(0,beforeCrash.events.length),beforeCrash.events);
    const rows = replay.events.filter(row=>row.turn_id===crashedTid && terminal.includes(row.type));
    assert.equal(rows.length,1,JSON.stringify(replay));
    const [end] = rows;
    assert.equal(end.type,"turn.failed");
    assert.equal(end.status,"interrupted");
    assert.equal(end.error,"gateway producer exited before the turn finished");
    assert.ok(end.seq > beforeCrash.events.at(-1).seq);
    if (firstTerminal) assert.deepEqual(end,firstTerminal);
    firstTerminal = end;
    if (generation === 0) {
      // Restore only the turn row. This is the state between the two recovery commits.
      await browser.evaluate(`(async () => {
        const {storagePort, connectStore} = await import('/storage.js');
        const store = connectStore(storagePort());
        try {
          await store.call(JSON.stringify({op:'sql',statements:[{
            sql:"UPDATE session_turn_state SET status='running',prior_outcome=NULL,content_json=NULL WHERE session_turn_soul_id=?1",
            values:[${JSON.stringify(crashedTid)}],
          }]}));
        } finally { store.close(); }
      })()`);
    }
  }
  const [, crashTranscript] = await gateway(`/v1/sessions/${crashedSid}/transcript`);
  assert.equal(crashTranscript.turns[0].status,"interrupted");
  assert.deepEqual(crashTranscript.turns[0].content.map(({id,...block})=>block),[{
    type:"error",code:"turn_interrupted",retryable:true,
    message:"Warning: Turn interrupted - the server was restarted before this answer could finalize. Re-send the message to retry.",
  }]);
  assert.equal(remote.calls.slice(runtimeAt).filter(([,call])=>call.op==="eval").length,1);
  console.log(`${browser.version}: the interrupted runtime turn has one saved event and is not run again`);
}
async function runTests() {
const home = await mkdtemp(join(tmpdir(),"vis-browser-turns-"));
try {
  origin = `http://127.0.0.1:${await listen(server,0)}`;
  peerStart = `http://127.0.0.1:${await listen(vendor,0)}`;
  browser = await openBrowser(home,`${origin}/`);
  if (process.argv.includes("--worker-loss")) {
    await workerLoss({tool:descriptor,url:origin.replace("http:", "ws:") + "/runtime"});
    return;
  }
  for (const scope of ["same","changed"]) {
    await start("chat",undefined,undefined,false,scope);
    const sid = await session();
    const tid = await turn(sid,`Browser park ${scope}.`);
    await waitFor(()=>parkCalls.get(scope) === 1,"The parked turn did not reach the provider.");
    const queued = await turn(sid,"Run after the parked turn.");
    const [cursor] = await event(sid,queued,["turn.queued"]);
    const [status, drain] = await gateway("/v1/admin/drain","POST",{timeout_ms:0,grace_ms:2000});
    assert.equal(status,200,JSON.stringify(drain));
    assert.deepEqual(drain,{parked:1,forced:1,running:0});
    await browser.restartWorker();
    await start("chat",undefined,undefined,false,scope === "same" ? scope : "different");
    const [, end] = await event(sid,tid,terminal,cursor);
    if (scope === "same") {
      assert.equal(end.type,"turn.completed");
      assert.equal((await event(sid,tid,["turn.started"],cursor))[1].resumed,true);
      assert.equal(parkCalls.get(scope),2);
      assert.equal((await event(sid,queued,terminal,cursor))[1].type,"turn.completed");
    } else {
      assert.equal(end.type,"turn.failed");
      assert.equal(end.status,"interrupted");
      assert.equal(parkCalls.get(scope),1);
      const [, held] = await gateway(`/v1/sessions/${sid}/turns?status=queued`);
      assert.equal(typeof held.queue_paused.at,"number");
      assert.deepEqual(held.queue_paused,{reason:"turn_interrupted",held:1,gen:1,at:held.queue_paused.at});
    }
    await browser.restartWorker();
  }
  await start("chat","/broker/fixture");
  const slashSession = await session();
  const turnPath = `/v1/sessions/${slashSession}/turns`;
  const beforeSlashes = providerRequests;
  for (const [command, code, error] of [
    ["/cd /somewhere",409,"workspace-unavailable"],
    ["/test",503,"extension-tests-unavailable"],
    ["/net-probe https://example.invalid",503,"network-filters-unavailable"],
    ["/reload",503,"extensions-unavailable"],
  ]) {
    const [status, refusal] = await gateway(turnPath,"POST",{request:command});
    assert.equal(status,code,JSON.stringify(refusal));
    assert.equal(refusal.error.type,error);
  }
  for (const [command, answer] of [
    ["/cd", /Root:/], ["/rename Browser slash fixture", /Renamed session/],
    ["/slashes", /"name": "\/reload"/], ["/usage", /"usage"/],
  ]) {
    const id = await turn(slashSession,command);
    const [, end] = await event(slashSession,id,terminal);
    assert.equal(end.type,"turn.completed",JSON.stringify(end));
    assert.match((await gateway(`${turnPath}/${id}`))[1].content[0].markdown,answer);
  }
  assert.equal(providerRequests,beforeSlashes,"Local commands must not call a model.");
  const [contextStatus, context] = await gateway(`/v1/sessions/${slashSession}/context`);
  assert.equal(contextStatus,200,JSON.stringify(context));
  assert.equal(context.session_env.host.type,"browser");
  assert.deepEqual(context.session_scope,{turn:4,iter:1,next_form:1});
  const [unconnected] = await gateway("/v1/providers/fixture/auth/start","POST",{});
  assert.equal(unconnected,503,"The browser cannot sign in to the broker without its own session.");
  assert.equal(await browser.evaluate("fetch('/fixture/broker-session',{method:'POST'}).then(r=>r.status)"),204);
  // As in Vis, the first model request names an untitled session.
  const [untitledStatus, untitled] = await gateway("/v1/sessions","POST",{});
  assert.equal(untitledStatus,201,JSON.stringify(untitled));
  const named = await turn(untitled.id,"Name this session. More text");
  const [, namedEnd] = await event(untitled.id,named,terminal);
  assert.equal(namedEnd.type,"turn.completed",JSON.stringify(namedEnd));
  // The local title comes first; the model title then replaces it once.
  const titleOf = async () => (await gateway(`/v1/sessions/${untitled.id}`))[1].title;
  assert.ok(["Name this session","Fixture title"].includes(await titleOf()));
  for (let i=0; i<100 && await titleOf() !== "Fixture title"; i++) await sleep(50);
  assert.equal(await titleOf(),"Fixture title");
  for (const style of paths.values()) {
    await start(style, style === "chat" ? "/broker/fixture" : undefined);
    const sid = await session();
    const request = {request:"Run a text turn.",idempotency_key:"browser-receipt"};
    const [submitted, admission] = await gateway(`/v1/sessions/${sid}/turns`,"POST",request);
    assert.equal(submitted,202,JSON.stringify(admission));
    assert.equal(admission.request_preview, request.request);
    const tid = admission.turn_id;
    const [, end] = await event(sid,tid,terminal).catch(async error => {
      const [status, response] = await gateway(`/v1/sessions/${sid}/turns/${tid}`);
      throw new Error(`${style}: no terminal event; turn read ${status}: ${JSON.stringify(response)}`,{cause:error});
    });
    assert.equal(end.type,"turn.completed",JSON.stringify(end));
    const [status, transcript] = await gateway(`/v1/sessions/${sid}/transcript`);
    assert.equal(status,200,JSON.stringify(transcript));
    assert.equal(transcript.turns[0].turn_id,tid);
    assert.match(JSON.stringify(transcript),new RegExp(`Reply from ${style}`));
    const [turnStatus, turnData] = await gateway(`/v1/sessions/${sid}/turns/${tid}`);
    assert.equal(turnStatus,200,JSON.stringify(turnData));
    assert.equal(turnData.status,"completed");
    assert.equal(turnData.turn_id,tid);
    assert.equal(turnData.confidence,null);
    assert.deepEqual(turnData.content,end.content,"The detail read keeps the live presentation IDs.");
    assert.notEqual(transcript.turns[0].content[0].id,end.content[0].id,"The transcript keeps the saved presentation IDs.");
    if (style === "chat") {
      assert.ok(Math.abs(turnData.cost.input_uncached_cost - 0.00005) < 1e-12);
      assert.ok(Math.abs(turnData.cost.cache_read_cost - 0.000002) < 1e-12);
      assert.equal(turnData.cost.cache_write_cost,0);
      assert.ok(Math.abs(turnData.cost.output_cost - 0.000045) < 1e-12);
      const [metricsStatus, metrics] = await browser.evaluate(`call('/metrics', 'GET', undefined,
        {accept:'application/json'}).then(async r => [r.status, await r.json()])`);
      assert.equal(metricsStatus, 200);
      assert.equal(metrics.turn_concurrency_limit, 50);
      const totals = metrics.per_session[sid];
      assert.deepEqual([totals.turns, totals.tokens_input, totals.tokens_output], [1, 12, 3]);
      assert.ok(Math.abs(totals.cost_total - 0.000097) < 1e-12);
      assert.ok(metrics.replay_events_retained > 0);
      assert.match(await browser.evaluate(`call('/metrics', 'GET').then(r => r.text())`),
        /^vis_turn_tokens_total\{kind="input"\} [1-9]\d*$/m);
    }
    await browser.restartWorker();
    if (style === "chat") {
      await start(style, "/broker/fixture");
      const [retried, receipt] = await gateway(`/v1/sessions/${sid}/turns`,"POST",request);
      assert.equal(retried,200,JSON.stringify(receipt));
      assert.equal(receipt.turn_id,tid);
      assert.equal(receipt.status,"completed");
      const cursor = `/v1/sessions/${sid}/events-since?cursor=0`;
      const [replayStatus, page] = await gateway(`${cursor}&replay=full`);
      assert.equal(replayStatus, 200, JSON.stringify(page));
      assert.equal(page.events.filter(event => event.type === "chunk.response-parse"
        && event.turn_id === tid).length, 1, "The raw log retains the parse event after restart.");
      const [refused, error] = await gateway(`${cursor}&replay=settled`);
      assert.equal(refused, 400, JSON.stringify(error));
      assert.equal(error.error.type, "bad-request");
      const [code, {usage}] = await gateway(`/v1/sessions/${sid}/usage`);
      assert.equal(code,200);
      assert.equal(usage.turn_count,1);
      assert.equal(usage.iteration_count,1);
      assert.equal(usage.input_tokens,12);
      assert.equal(usage.input_regular_tokens,10);
      assert.equal(usage.input_cache_read_tokens,2);
      assert.equal(usage.output_tokens,3);
      assert.ok(Math.abs(usage.cost_usd - 0.000097) < 1e-12);
      assert.equal(usage.health.last_request_tokens,12);
      assert.equal(usage.health.stale,false);
      const [, after] = await gateway(`/v1/sessions/${sid}/turns/${tid}`);
      assert.equal(after.tokens.input,12);
      assert.equal(after.tokens.output,3);
      assert.ok(Math.abs(after.cost.total_cost - 0.000097) < 1e-12);
      assert.equal(after.cost.cache_read_cost,undefined,"No old turn is repriced after restart.");
      const [traceStatus, trace] = await gateway(`/v1/sessions/${sid}/turns/${tid}/trace`);
      assert.equal(traceStatus,200,JSON.stringify(trace));
      assert.equal(trace.iterations.length,1);
      assert.deepEqual(trace.iterations[0].llm_selected,{provider:"fixture",model});
      for (const key of ["duration_ms","llm_full_duration_ms"]) {
        assert.ok(Number.isInteger(trace.iterations[0][key]) && trace.iterations[0][key] >= 0,
          `${key} is missing from the saved model step`);
      }
      assert.equal(trace.iterations[0].is_returned_empty_code,true);
      assert.equal(trace.iterations[0].forms,undefined);
      await browser.restartWorker();
    }
  }
  await start("messages");
  const fallbackSession = await session();
  const fallbackTurn = await turn(fallbackSession,"Use the serving model fallback.");
  const [, fallbackEnd] = await event(fallbackSession,fallbackTurn,terminal);
  assert.equal(fallbackEnd.type,"turn.completed",JSON.stringify(fallbackEnd));
  await browser.restartWorker();
  await start("messages");
  const [fallbackStatus, fallbackTrace] = await gateway(`/v1/sessions/${fallbackSession}/turns/${fallbackTurn}/trace`);
  assert.equal(fallbackStatus,200,JSON.stringify(fallbackTrace));
  assert.equal(fallbackTrace.iterations.length,1);
  const fallbackStep = fallbackTrace.iterations[0];
  assert.equal(fallbackStep.is_llm_fallback,true);
  assert.deepEqual(fallbackStep.llm_selected,{provider:"fixture",model});
  assert.deepEqual(fallbackStep.llm_actual,{provider:"fixture",model:"fixture-served"});
  assert.deepEqual(fallbackStep.llm_routing_trace,[{"event/type":"llm.routing/model-fallback",
    "from-model":model,"to-model":"fixture-served",reason:"refusal",category:"test-policy"}]);
  await browser.restartWorker();
  await start("responses");
  const imageSession = await session();
  const imageTurn = await turn(imageSession,"Make the fixture image.");
  const [, imageEnd] = await event(imageSession,imageTurn,terminal);
  assert.equal(imageEnd.type,"turn.completed",JSON.stringify(imageEnd));
  await browser.restartWorker();
  await start("responses");
  const [imagesStatus, {artifacts:images}] = await gateway(`/v1/sessions/${imageSession}/artifacts`);
  assert.equal(imagesStatus,200);
  assert.equal(images.length,1);
  const {turn_id,iteration_id,index,kind,media_type,audience,size} = images[0];
  const expected = Buffer.from(png,"base64");
  assert.deepEqual([turn_id,index,kind,media_type,audience,size],
    [imageTurn,0,"image","image/png","user",expected.length]);
  assert.equal(images[0].base64,undefined);
  const [transcriptStatus,imageTranscript] = await gateway(`/v1/sessions/${imageSession}/transcript`);
  assert.equal(transcriptStatus,200);
  assert.match(JSON.stringify(imageTranscript),/Image attached/);
  assert.ok(JSON.stringify(imageTranscript).includes(images[0].attachment_id));
  const attachment = `iterations/${iteration_id}/attachments/${index}`;
  const url = `/v1/sessions/${imageSession}/${attachment}`;
  const [bytesStatus,mime,bytes] = await browser.evaluate(`call(${JSON.stringify(url)},'GET').then(async response =>
    [response.status,response.headers.get('content-type'),Array.from(new Uint8Array(await response.arrayBuffer()))])`);
  assert.equal(bytesStatus,200);
  assert.equal(mime,"image/png");
  assert.deepEqual(Buffer.from(bytes),expected);
  const [wrongSession] = await gateway(`/v1/sessions/${await session()}/${attachment}`);
  assert.equal(wrongSession,404);
  await browser.restartWorker();
  // The session-title fixture turn and the chat style turn.
  assert.deepEqual(brokerCalls,[false,false]);
  await start("chat","/broker/fixture");
  assert.equal(await browser.evaluate("fetch('/fixture/broker-session',{method:'POST'}).then(r=>r.status)"),204);
  const routed = await session();
  const [, pin] = await gateway(`/v1/sessions/${routed}/model`);
  assert.deepEqual(pin.default,{provider:"fixture",model});
  const authRoute = "/v1/providers/fixture/auth";
  const [begin, flow] = await gateway(`${authRoute}/start`,"POST",{});
  assert.equal(begin,200,JSON.stringify(flow));
  assert.equal(flow.kind,"pkce");
  const [finish, signedIn] = await gateway(`${authRoute}/complete`,"POST",{flow_id:flow.flow_id,code:"loopback-scripted-callback"});
  assert.equal(finish,200,JSON.stringify(signedIn));
  assert.deepEqual(signedIn,{status:"authenticated"});
  const [, polled] = await gateway(`${authRoute}/poll`,"POST",{flow_id:flow.flow_id});
  assert.deepEqual(polled,signedIn);
  const testMcp = "/v1/mcp/servers/actions/test";
  const [stdio, refusal] = await gateway(testMcp,"POST",{name:"fixture-mcp",server:{transport:"stdio",command:"never-run"}});
  assert.equal(stdio,503,JSON.stringify(refusal));
  assert.equal(refusal.error.type,"stdio-unavailable");
  const mcp = {name:"fixture-mcp",server:{transport:"streamable_http",url:"https://fixture.invalid/mcp"}};
  const [mcpStatus, checked] = await gateway(testMcp,"POST",mcp);
  assert.equal(mcpStatus,200,JSON.stringify(checked));
  assert.deepEqual(checked.tools,[{name:"lookup",description:"Read the fixture"}]);
  const [created, createdMcp] = await gateway("/v1/mcp/servers","POST",mcp);
  assert.equal(created,200,JSON.stringify(createdMcp));
  await browser.restartWorker();
  await start("chat","/broker/fixture");
  assert.equal(await browser.evaluate("fetch('/fixture/broker-session',{method:'POST'}).then(r=>r.status)"),204);
  const [, listedMcp] = await gateway("/v1/mcp/servers");
  assert.deepEqual(listedMcp.servers.map(row=>row.name),["fixture-mcp"]);
  const [started, startedMcp] = await gateway("/v1/mcp/servers/fixture-mcp/actions/start","POST",{});
  assert.equal(started,200,JSON.stringify(startedMcp));
  const [rpcStatus, rpcReply] = await gateway(`/v1/sessions/${routed}/mcp-apps/rpc`,"POST",{server:"fixture-mcp",method:"tools/list"});
  assert.equal(rpcStatus,200,JSON.stringify(rpcReply));
  assert.deepEqual(rpcReply.result?.tools,checked.tools,JSON.stringify(rpcReply));
  await browser.restartWorker();
  await start("chat","/broker/fixture",undefined,true);
  assert.equal(await browser.evaluate("fetch('/fixture/broker-session',{method:'POST'}).then(r=>r.status)"),204);
  const [slashStatus, slash] = await gateway(`/v1/sessions/${routed}/slashes`);
  assert.equal(slashStatus,200,JSON.stringify(slash));
  assert.equal(slash.commands.at(-1).name,"/fixture");
  const [reloadStatus, reloaded] = await gateway("/v1/extensions/reload","POST",{scope:"global"});
  assert.equal(reloadStatus,200,JSON.stringify(reloaded));
  assert.equal(reloaded.loaded,1);
  assert.ok(reloaded.reload_id);
  const reloadTurn = await turn(slashSession,"/reload --all");
  const [, reloadEvent] = await event(slashSession,reloadTurn,terminal);
  assert.equal(reloadEvent.type,"turn.completed",JSON.stringify(reloadEvent));
  await browser.restartWorker();
  await start("chat","/broker/fixture",undefined,false,undefined,{profile:{id:"openrouter",metadata:true}});
  assert.equal(await browser.evaluate("fetch('/fixture/broker-session',{method:'POST'}).then(r=>r.status)"),204);
  const [modelStatus, modelList] = await gateway("/v1/providers/openrouter/models?show_all=1");
  assert.equal(modelStatus,200,JSON.stringify(modelList));
  assert.deepEqual(modelList.models,[model,"fixture/discovered"]);
  const [quotaStatus, quota] = await gateway("/v1/providers/openrouter/limits");
  assert.equal(quotaStatus,200,JSON.stringify(quota));
  assert.equal(quota.report.dynamic.limits[0].remaining,6);
  assert.doesNotMatch(JSON.stringify(quota),/never-public/);
  const [otherStatus, otherQuota] = await gateway("/v1/providers/unknown/limits");
  assert.equal(otherStatus,200,JSON.stringify(otherQuota));
  assert.equal(otherQuota.report.status,"unknown-provider");
  await browser.restartWorker();
  for (const style of paths.values()) {
    await start(style);
    const sid = await session();
    const cancelled = await turn(sid,"hold fixture cancel");
    await waitFor(()=>accepted.has(`${style}:cancel`),"The provider did not hold the request.");
    const queued = await turn(sid,"Run the queued request.");
    const [status, queue] = await gateway(`/v1/sessions/${sid}/turns?status=queued`);
    assert.equal(status,200);
    assert.equal(queue.turns[0].turn_id,queued);
    const [cancel] = await gateway(`/v1/sessions/${sid}/turns/${cancelled}/cancel`,"POST");
    assert.equal(cancel,202);
    const [cursor, cancelEvent] = await event(sid,cancelled,terminal).catch(async error => {
      const [status, response] = await gateway(`/v1/sessions/${sid}/turns/${cancelled}`);
      throw new Error(`${style}: no cancellation event; turn read ${status}: ${JSON.stringify(response)}`,{cause:error});
    });
    assert.equal(cancelEvent.type,"turn.cancelled",JSON.stringify(cancelEvent));
    await waitFor(()=>accepted.get(`${style}:cancel`),"Cancellation did not close the provider stream.");
    const [, dropped] = await event(sid,queued,["turn.queued.deleted"]);
    assert.equal(dropped.reason,"cancelled");
    assert.ok(cursor);
    const interrupted = await turn(sid,"hold fixture restart");
    await waitFor(()=>accepted.has(`${style}:restart`),"The restart turn did not reach the provider.");
    const resumed = await turn(sid,"Run after the worker starts again.");
    const [prior] = await event(sid,resumed,["turn.queued"]);
    await browser.restartWorker();
    await start(style);
    const [, held] = await gateway(`/v1/sessions/${sid}/turns?status=queued`);
    assert.equal(held.turns[0].turn_id,resumed);
    assert.equal(typeof held.queue_paused.at,"number");
      assert.deepEqual(held.queue_paused,{reason:"turn_interrupted",held:1,gen:1,at:held.queue_paused.at});
    const [drained, blocked] = await gateway(`/v1/sessions/${sid}/drain-queue`,"POST");
    assert.equal(drained,200);
    assert.equal(blocked.turn,null);
    const [resume] = await gateway(`/v1/sessions/${sid}/resume-queue`,"POST");
    assert.equal(resume,200);
    const [, finished] = await event(sid,resumed,terminal,prior);
    assert.equal(finished.type,"turn.completed",JSON.stringify(finished));
    const [, data] = await gateway(`/v1/sessions/${sid}/transcript`);
    assert.equal(data.turns.find(t=>t.turn_id===interrupted).status,"interrupted");
    assert.match(JSON.stringify(data.turns.find(t=>t.turn_id===resumed)),new RegExp(`Reply from ${style}`));
    await browser.restartWorker();
  }
  for (const available of [true,false]) {
    await browser.restartWorker();
    const url = available ? origin.replace("http:", "ws:") + "/runtime" : undefined;
    await start("chat",undefined,{tool:descriptor,url});
    const id = await session();
    const tid = await turn(id,"Run the runtime fixture.");
    const [, end] = await event(id,tid,terminal);
    assert.equal(end.type,"turn.completed",JSON.stringify(end));
    const [, transcript] = await gateway(`/v1/sessions/${id}/transcript`);
    assert.match(JSON.stringify(transcript),available ? /Runtime result observed/ : /runtime unavailable/);
    if (available) {
      const [forkStatus, refused] = await gateway(`/v1/sessions/${id}/forks`,"POST",{through_turn_id:tid});
      assert.equal(forkStatus,503,JSON.stringify(refused));
      assert.equal(refused.error.type,"runtime-unavailable");
      assert.deepEqual(remote.calls.map(([,call])=>call.op),["hello","bind_data","bind_tools","eval"]);
      await waitFor(()=>remote.closed.has(1),"The finished turn did not release its runtime.");
      const idle = await session();
      const running = await turn(idle,"Run the runtime fixture hold fixture runtime.");
      await waitFor(()=>remote.calls.some(([,call])=>call.source==="hold fixture runtime"),"The runtime did not receive eval.");
      const [code] = await gateway(`/v1/sessions/${idle}/turns/${running}/cancel`,"POST");
      assert.equal(code,202);
      const [, cancelled] = await event(idle,running,terminal);
      assert.equal(cancelled.type,"turn.cancelled");
      await waitFor(()=>remote.closed.has(2),"The cancelled turn did not release its runtime.");
    }
  }
  assert.equal(remote.calls.length,8);
  await browser.restartWorker();
  await start("chat",undefined,{tool:descriptor,language:"fixture-worker"},false,undefined,{worker:true,workerDeadline:3500});
  const [workerSessionStatus, workerSession] = await gateway("/v1/sessions","POST",{runtime_id:"fixture-worker"});
  assert.equal(workerSessionStatus,201,JSON.stringify(workerSession));
  const workerSid = workerSession.id;
  const promptRoute = `/v1/sessions/${workerSid}/prompt`;
  const [badAudience, audienceError] = await gateway(`${promptRoute}?audience=unknown`);
  assert.equal(badAudience,400,JSON.stringify(audienceError));
  assert.equal(audienceError.error.type,"invalid-audience");
  const [promptStatus, inspected] = await gateway(promptRoute);
  const haveTokens = await readFile(new URL("../target/web/tokenizer/o200k_base.tiktoken",import.meta.url)).then(() => true, () => false);
  if (process.env.VIS_BROWSER_REQUIRE_TOKENIZER === "1") assert.ok(haveTokens,"Stage the prompt vocabulary.");
  assert.equal(promptStatus,haveTokens ? 200 : 503,JSON.stringify(inspected));
  if (!haveTokens) assert.equal(inspected.error.type,"tokenizer-unavailable");
  const workerTurn = await turn(workerSid,"Run the runtime fixture.");
  const [, workerEnd] = await event(workerSid,workerTurn,terminal);
  assert.equal(workerEnd.type,"turn.completed",JSON.stringify(workerEnd));
  if (haveTokens) {
    assert.deepEqual(inspected.runtimes,["fixture-worker"]);
    assert.equal(inspected.runtime.tool_name,descriptor.name);
    const digest = text => createHash("sha256").update(text).digest("hex").slice(0,16);
    assert.deepEqual(inspected.messages.map(message => message.digest),modelSystem.map(digest));
    assert.equal(inspected.messages[0].parts[0].label,"Agent name");
    const whole = modelSystem.join("\n\n");
    assert.equal(inspected.digest,digest(whole));
    assert.equal(inspected.chars,whole.length);
    assert.ok(inspected.tokens > 0);
  }
  const [, iterationEvent] = await event(workerSid,workerTurn,["iteration.completed"]);
  assert.equal(iterationEvent.attachments.length,1);
  assert.equal(iterationEvent.attachments[0].filename,"worker-result.txt");
  assert.equal(iterationEvent.attachments[0].base64,undefined);
  const [, workerTranscript] = await gateway(`/v1/sessions/${workerSid}/transcript`);
  assert.match(JSON.stringify(workerTranscript),/Runtime result observed/);
  const [, trajectory] = await gateway(`/v1/sessions/${workerSid}/trajectory.json`);
  assert.equal(trajectory.agent.model_name,model);
  assert.ok(trajectory.steps.some(step => step.tool_calls?.some(call => call.function_name === descriptor.name)));
  async function workerRecord(index, state) {
    for (let i=0;i<100;i++) {
      const record = await browser.evaluate(`window.fixtureWorkers[${index}] || null`);
      if (record?.[state]) { assert.equal(record.type,"module"); return; }
      await sleep(50);
    }
    throw new Error(`The module worker did not report ${state}.`);
  }
  await workerRecord(0,"terminated");
  const cancelSid = await session();
  const cancelTid = await turn(cancelSid,"Run the runtime fixture hold fixture runtime.");
  await workerRecord(1,"running");
  assert.equal((await gateway(`/v1/sessions/${cancelSid}/turns/${cancelTid}/cancel`,"POST"))[0],202);
  assert.equal((await event(cancelSid,cancelTid,terminal))[1].type,"turn.cancelled");
  await workerRecord(1,"terminated");
  const floodSid = await session();
  const floodTid = await turn(floodSid,"Run the runtime fixture flood fixture output.");
  assert.equal((await event(floodSid,floodTid,terminal))[1].type,"turn.failed");
  await workerRecord(2,"terminated");
  const deadSid = await session();
  const deadTid = await turn(deadSid,"Run the runtime fixture hold fixture runtime.");
  await workerRecord(3,"running");
  await workerRecord(3,"terminated");
  assert.equal((await event(deadSid,deadTid,terminal))[1].type,"turn.failed");
  const freshSid = await session();
  const freshTid = await turn(freshSid,"Run the runtime fixture.");
  assert.equal((await event(freshSid,freshTid,terminal))[1].type,"turn.completed");
  await workerRecord(4,"terminated");
  await browser.evaluate("window.fixtureRuntime.close()");
  console.log(`${browser.version}: module Worker per lease, bounded output and host calls, cancel, busy deadline, and fresh lease`);
  await browser.restartWorker();
  await start("chat");
  const [artifactStatus, workerArtifacts] = await gateway(`/v1/sessions/${workerSid}/artifacts`);
  assert.equal(artifactStatus,200,JSON.stringify(workerArtifacts));
  assert.equal(workerArtifacts.artifacts.length,1);
  const workerFile = workerArtifacts.artifacts[0];
  assert.equal(workerFile.attachment_id,iterationEvent.attachments[0].attachment_id);
  assert.equal(workerFile.tool_call_id,iterationEvent.attachments[0].tool_call_id);
  const workerUrl = `/v1/sessions/${workerSid}/iterations/${workerFile.iteration_id}/attachments/${workerFile.index}`;
  assert.deepEqual(await browser.evaluate(`call(${JSON.stringify(workerUrl)},'GET').then(async response =>
    [response.status,response.headers.get('content-type'),await response.text()])`),[200,"text/plain","Worker fixture bytes."]);
  assert.equal((await gateway(workerUrl.replace(workerSid,await session())))[0],404);
  await browser.restartWorker();
  const runtime = {tool:descriptor,url:origin.replace("http:", "ws:") + "/runtime"};
  await workerLoss(runtime);

  await browser.restartWorker();
  await start("chat",undefined,{tool:descriptor,url:origin.replace("http:", "ws:") + "/runtime"});
  let savedInput;
  for (const submit of [true,false]) {
    const inputSid = await session();
    const inputTurn = await turn(inputSid,"Run the runtime fixture and ask for fixture input.");
    let input;
    for (let i=0;i<100 && !input;i++) {
      const [, waiting] = await gateway(`/v1/sessions/${inputSid}/views/input`);
      input = waiting.requests?.[0];
      if (!input) await sleep(50);
    }
    assert.equal(input?.title,"Fixture question");
    if (submit) {
      const [action, answer] = await gateway(`/v1/sessions/${inputSid}/views/${input.id}/actions`,"POST",{
        action:"submit",values:{answer:"private fixture answer"}});
      assert.equal(action,200,JSON.stringify(answer));
      assert.equal(answer.is_accepted,true);
    } else {
      const [cancel] = await gateway(`/v1/sessions/${inputSid}/turns/${inputTurn}/cancel`,"POST");
      assert.equal(cancel,202);
    }
    const [, end] = await event(inputSid,inputTurn,terminal);
    assert.equal(end.type,submit ? "turn.completed" : "turn.cancelled");
    for (let i=0;i<100;i++) {
      const [, waiting] = await gateway(`/v1/sessions/${inputSid}/views/input`);
      if (waiting.requests?.length === 0) break;
      if (i===99) throw new Error("The runtime left an input View open.");
      await sleep(50);
    }
    const [, afterInput] = await gateway(`/v1/sessions/${inputSid}/transcript`);
    assert.doesNotMatch(JSON.stringify(afterInput),/private fixture answer/);
    if (submit) {
      assert.match(JSON.stringify(afterInput),/Runtime result observed/);
      savedInput = {sid:inputSid,id:input.id};
    }
  }
  await browser.restartWorker();
  await start("chat",undefined,{tool:descriptor,url:origin.replace("http:", "ws:") + "/runtime",council:true});
  const [replayStatus, inputReplay] = await gateway(`/v1/sessions/${savedInput.sid}/events-since?cursor=0&replay=full`);
  assert.equal(replayStatus,200,JSON.stringify(inputReplay));
  assert.ok(inputReplay.events.some(event=>event.type==="view.open" && event.view_id===savedInput.id),
    "A session View must use the turn journal.");
  const [createdLeader, leader] = await gateway("/v1/sessions","POST",{title:"Browser Council",root:"/team"});
  assert.equal(createdLeader,201,JSON.stringify(leader));
  const [groupStatus, group] = await gateway(`/v1/sessions/${leader.id}/council`);
  assert.equal(groupStatus,200,JSON.stringify(group));
  const leaderTurn = await turn(leader.id,"Browser Council leader.");
  await waitFor(()=>childWaiting && leaderWaiting && remote.results.has("child"),"The Council child or final-answer gate did not start.");
  const child = remote.results.get("child");
  const [listStatus, members] = await gateway(`/v1/sessions/${leader.id}/council/members`);
  assert.equal(listStatus,200,JSON.stringify(members));
  assert.deepEqual(new Set(members.map(item=>item.session_id)), new Set([leader.id,child.session_id]));
  childGate.resolve();
  const timeline = `/v1/sessions/${leader.id}/agents/${child.id}/timeline`;
  let completed;
  for (let i=0;i<100 && !completed;i++) {
    const [code, read] = await gateway(timeline);
    assert.equal(code,200,JSON.stringify(read));
    completed = read.items.find(row=>row.kind==="finished");
    if (!completed) await sleep(50);
  }
  assert.equal(completed?.status,"completed");
  assert.equal(completed.outcome,"passed");
  assert.equal(remote.results.get("result"),true);
  leaderGate.resolve();
  const [, leaderEnd] = await event(leader.id,leaderTurn,terminal).catch(async error => {
    const [status, response] = await gateway(`/v1/sessions/${leader.id}/turns/${leaderTurn}`);
    throw new Error(`Council leader did not publish an end; turn read ${status}: ${JSON.stringify(response)}`,{cause:error});
  });
  assert.equal(leaderEnd.type,"turn.completed",JSON.stringify(leaderEnd));
  assert.match(JSON.stringify(leaderEnd.content), /Browser leader checked the child/);
  await browser.restartWorker();
  await start("chat");
  const [, checkedTeam] = await gateway(timeline);
  assert.equal(checkedTeam.items.find(row=>row.kind==="finished")?.text,"Browser verification passed.");
  const [, childText] = await gateway(`/v1/sessions/${child.session_id}/transcript`);
  assert.match(JSON.stringify(childText),/Browser child finished/);
  const budgetSid = await session();
  const budgetTurn = await turn(budgetSid,"/goal --budget 2 Browser budget fixture.");
  const [, budgetEnd] = await event(budgetSid,budgetTurn,terminal).catch(async error => {
    const [, turnState] = await gateway(`/v1/sessions/${budgetSid}/turns/${budgetTurn}`);
    const [, sessionState] = await gateway(`/v1/sessions/${budgetSid}`);
    throw new Error(`Goal received ${budgetRequests} requests; ${JSON.stringify([turnState,sessionState.goal])}`,{cause:error});
  });
  assert.equal(budgetEnd.type,"turn.completed",JSON.stringify(budgetEnd));
  assert.equal(budgetRequests,2);
  await browser.restartWorker();
  await start("chat",undefined,{tool:descriptor,url:origin.replace("http:", "ws:") + "/runtime"});
  const [, budgetSession] = await gateway(`/v1/sessions/${budgetSid}`);
  assert.equal(budgetSession.goal.status,"budget_limited");
  assert.equal(budgetSession.goal.iterations_used,2);
  assert.equal(budgetSession.goal.tokens_used,30);
  const controlTurn = await turn(budgetSid,"/goal --cancel");
  assert.equal((await event(budgetSid,controlTurn,terminal))[1].type,"turn.completed");
  assert.equal(budgetRequests,2);
  assert.equal((await gateway(`/v1/sessions/${budgetSid}`))[1].goal.status,"cancelled");
  const completionSid = await session();
  const completionTurn = await turn(completionSid,"/goal --budget 4 Browser completion fixture.");
  assert.equal((await event(completionSid,completionTurn,terminal))[1].type,"turn.completed");
  assert.equal(remoteGoalRequests,2);
  assert.equal(remote.results.get("goal"),true);
  assert.equal((await gateway(`/v1/sessions/${completionSid}`))[1].goal.status,"complete");
  const files = await session();
  for (const [path, body, status, type] of [
    ["run", {code:"never-run"}, 503, "runtime-unavailable"],
    ["bash", {command:"never-run"}, 403, "permission-denied"],
    ["turns", {request:"Reject a local file",attachments:[{storage_uri:"file:///never-read"}]}, 503, "runtime-unavailable"],
  ]) {
    const [code, reply] = await gateway(`/v1/sessions/${files}/${path}`,"POST",body);
    assert.equal(code,status,JSON.stringify(reply));
    assert.equal(reply.error.type,type);
  }
  const [submitted, withFile] = await gateway(`/v1/sessions/${files}/turns`,"POST",{
    request:"Save a fixture attachment",attachments:[{filename:"fixture.txt",media_type:"text/plain",base64:"Zml4dHVyZQ=="}]});
  assert.ok([200,201,202].includes(submitted),`${submitted}: ${JSON.stringify(withFile)}`);
  assert.equal((await event(files,withFile.turn_id,terminal))[1].type,"turn.completed");
  await browser.restartWorker();
  await start("chat");
  const attachmentRoute = `/v1/sessions/${files}/turns/${withFile.turn_id}/attachments`;
  const [filesStatus, saved] = await gateway(attachmentRoute);
  assert.equal(filesStatus,200,JSON.stringify(saved));
  const [file] = saved.attachments;
  assert.equal(file.filename,"fixture.txt");
  assert.equal(file.base64,"Zml4dHVyZQ==");
  const [, described] = await gateway(`${attachmentRoute}?transcription_only=true`);
  assert.equal(described.attachments[0].base64,undefined);
  const [download, body] = await browser.evaluate(`call(${JSON.stringify(`${attachmentRoute}/${file.id}`)}).then(async r=>[r.status,await r.text()])`);
  assert.equal(download,200,body);
  assert.equal(body,"fixture");
  const wrong = await session();
  const [, hidden] = await gateway(`/v1/sessions/${wrong}/turns/${withFile.turn_id}/attachments`);
  assert.deepEqual(hidden.attachments,[]);
  // Reopen the OPFS store from a new worker. A saved App keeps its scope and ID.
  const scoped = await session();
  const other = await session();
  const app = title => ({owner:"fixture",envelope:{view:{title,placement:"attachment",key:"board",
    nodes:[{id:"heading",type:"status",text:"Fixture",tone:"running"}]}}});
  const [globalStatus, globalApp] = await gateway("/v1/apps","POST",app("Global fixture"));
  assert.equal(globalStatus,200,JSON.stringify(globalApp));
  const [scopedStatus, scopedApp] = await gateway(`/v1/sessions/${scoped}/apps`,"POST",app("Session fixture"));
  assert.equal(scopedStatus,200,JSON.stringify(scopedApp));
  const [archiveStatus, archived] = await gateway(`/v1/sessions/${scoped}/apps`,"POST",{
    owner:"fixture",envelope:{op:"archive",view_id:scopedApp.view_id}});
  assert.equal(archiveStatus,200,JSON.stringify(archived));
  assert.equal(archived.is_archived,true);
  await browser.restartWorker();
  await start("chat");
  const [restoreStatus, restored] = await gateway(`/v1/apps/${globalApp.view_id}`);
  assert.equal(restoreStatus,200,JSON.stringify(restored));
  assert.equal(restored.view.title,"Global fixture");
  const [, listed] = await gateway(`/v1/sessions/${scoped}/views/live?archived=true`);
  assert.deepEqual(listed.views.map(v=>v.id),[scopedApp.view_id]);
  const [wrongScope] = await gateway(`/v1/sessions/${other}/views/live/${scopedApp.view_id}`);
  assert.equal(wrongScope,404);
  const [, adopted] = await gateway("/v1/apps","POST",app("Global fixture reopened"));
  assert.equal(adopted.view_id,globalApp.view_id);
  async function demoReady(expression) {
    for (let i=0;i<100;i++) {
      if (await browser.evaluate(expression)) return;
      await sleep(50);
    }
    const status = await browser.evaluate(`document.querySelector('#chat-status')?.textContent`);
    throw new Error(`The chat page did not reach the expected state (${status ?? "no status"}).`);
  }
  // Use the real page, not the test-only gateway helper.
  for (const remember of [true,false]) {
    await browser.restartWorker();
    await browser.call("Page.navigate",{url:`${origin}/?demo=${remember ? 1 : 2}`});
    await demoReady(`location.search === "?demo=${remember ? 1 : 2}" && document.readyState === 'complete'`);
    await browser.evaluate(`document.querySelector('#chat-setup').open = true`);
    await demoReady(`!document.querySelector('#provider fieldset').disabled`);
    await browser.evaluate(`(() => {
      const form = document.querySelector('#provider');
      form.elements.id.value = 'fixture';
      form.elements.model.value = ${JSON.stringify(model)};
      form.elements.endpoint.value = ${JSON.stringify(peerStart+'/v1')};
      form.elements.relay.value = '';
      form.elements.key.value = ${JSON.stringify(remember ? demoKey : '')};
      form.elements.remember.checked = ${remember};
      form.requestSubmit();
    })()`);
    await demoReady(`!document.querySelector('#chat').hidden`);
    await browser.evaluate(`(() => {
      const form = document.querySelector('#chat');
      form.elements.request.value = 'Demo profile'; form.requestSubmit();
    })()`);
    await demoReady(`document.querySelector('#chat-status').textContent === 'turn.completed' && document.querySelector('#reply').textContent.includes('Reply from chat')`);
  }
  assert.equal(demoRequests,2);
  assert.equal(await browser.evaluate(`(async () => {
    const basic = { id:'fixture', endpoint:${JSON.stringify(peerStart+'/v1')} };
    const root = await navigator.storage.getDirectory();
    const folder = await root.getDirectoryHandle('.vis-credentials');
    const names = [];
    for await (const name of folder.keys()) names.push(name);
    const bytes = await (await (await folder.getFileHandle(names[0])).getFile()).text();
    const secret = ${JSON.stringify(demoKey)};
    const noPlaintext = !bytes.includes(secret) && !JSON.stringify(localStorage).includes(secret)
      && !JSON.stringify(sessionStorage).includes(secret) && !location.href.includes(secret);
    const keys = await import('/credentials.js');
    const isolated = await keys.loadCredential({...basic, endpoint:'https://example.invalid/'}) === undefined;
    await keys.forgetCredential(basic);
    return names.length === 1 && noPlaintext && isolated && await keys.loadCredential(basic) === undefined;
  })()`),true);
  async function openHosted(reload) {
    if (reload) {
      // A page reload keeps this tab's sessionStorage. A process restart does not.
      await browser.call("Page.reload");
    } else {
      await browser.restartWorker();
      await browser.call("Page.navigate",{url:`${origin}/?hosted`});
    }
    await demoReady(`location.search === "?hosted" && document.readyState === 'complete'`);
    await browser.evaluate(`document.querySelector('#chat-setup').open = true`);
    await demoReady(`!document.querySelector('#provider fieldset').disabled`);
    await browser.evaluate(`document.querySelector('#provider').requestSubmit()`);
    await demoReady(`!document.querySelector('#chat').hidden`);
  }
  async function postHosted(request) {
    await browser.evaluate(`(() => {
      const form = document.querySelector('#chat');
      form.elements.request.value = ${JSON.stringify(request)};
      form.requestSubmit();
    })()`);
  }
  const done = `document.querySelector('#chat-status').textContent === 'turn.completed'`;
  const text = `document.querySelector('#reply').textContent`;
  await openHosted(false);
  await postHosted("Run a hosted text turn.");
  await demoReady(`${done} && ${text}.includes('Reply from chat')`);
  await postHosted("Run the runtime fixture.");
  await demoReady(`${done} && ${text}.includes('Runtime result observed')`);
  const before = await browser.evaluate(text);
  await openHosted(true);
  assert.equal(await browser.evaluate(text),before);
  await postHosted("Run the runtime fixture hold fixture runtime.");
  await waitFor(()=>remote.calls.some(([connection,call])=>connection > 3 && call.source==="hold fixture runtime"),"The hosted turn did not reach the runtime.");
  const lease = remote.calls.at(-1)[0];
  await demoReady(`!document.querySelector('#chat').elements.cancel.disabled`);
  await browser.evaluate(`document.querySelector('#chat').elements.cancel.click()`);
  await demoReady(`document.querySelector('#chat-status').textContent === 'turn.cancelled'`);
  await waitFor(()=>remote.closed.has(lease),"The cancelled hosted turn did not release its runtime.");
  assert.deepEqual(brokerCalls,[false,false,false,false,false,false]);
  assert.equal(upstreamBrokerCalls,brokerCalls.length);
  await browser.restartWorker();
  await start("chat",undefined,{...runtime,language:"fixture-runtime"});
  const [, direct] = await gateway("/v1/sessions","POST",{runtime_id:"fixture-runtime"});
  assert.ok(direct.id,JSON.stringify(direct));
  const steering = await session();
  const steeringTurn = await turn(steering,"Run the runtime fixture and ask for fixture input.");
  let input;
  for (let n=0;n<100 && !input;n++) {
    const [, views] = await gateway(`/v1/sessions/${steering}/views/input`);
    input = views.requests?.[0];
    if (!input) await sleep(50);
  }
  assert.ok(input,"The runtime did not open an input View.");
  const steer = {request:"Steer the active browser turn.",idempotency_key:"browser-steering-test"};
  const [steerStatus, {turn_id:steered}] = await gateway(`/v1/sessions/${steering}/turns`,"POST",steer);
  assert.equal(steerStatus,202);
  assert.deepEqual(await gateway(`/v1/sessions/${steering}/queue/send-now`,"POST"),[200,{marked:[steered],skipped:[]}]);
  const [steeringSubmitted] = await gateway(`/v1/sessions/${steering}/views/${input.id}/actions`,"POST",{
    action:"submit",values:{answer:"private fixture answer"},
  });
  assert.equal(steeringSubmitted,200);
  const [, delivered] = await event(steering,steered,["turn.queued.sent"]);
  assert.equal(delivered.into_turn_id,steeringTurn);
  const [, endSteering] = await event(steering,steeringTurn,terminal);
  assert.match(JSON.stringify(endSteering),/The active turn received the queued message/);
  const [, steeredQueue] = await gateway(`/v1/sessions/${steering}/turns?status=queued`);
  assert.equal(steeredQueue.turns.length,0);
  const directAt = remote.calls.length;
  assert.deepEqual(await gateway(`/v1/sessions/${direct.id}/run`,"POST",{code:"return fixture value"}),
    [200,{result:"Scripted runtime output",is_error:false}]);
  assert.deepEqual(remote.calls.slice(directAt).map(([,call])=>call.op),["hello","bind_tools","eval"]);
  await browser.restartWorker();
  await start("chat");
  const [unpaired, noRuntime] = await gateway(`/v1/sessions/${direct.id}/run`,"POST",{code:"return fixture value"});
  assert.equal(unpaired,503);
  assert.equal(noRuntime.error.type,"runtime-unavailable");
  const [steerAgain, sent] = await gateway(`/v1/sessions/${steering}/turns`,"POST",steer);
  assert.equal(steerAgain,200,JSON.stringify(sent));
  assert.equal(sent.turn_id,steered);
  assert.equal(sent.status,"sent");
  assert.equal(sent.into_turn_id,steeringTurn);
  console.log(`${browser.version}: five provider styles, SSE, parked and interrupted queue restart, wrapped key, hosted relay, remote input, Council and goal turns, OPFS reload, image persistence, and runtime cancel`);
} finally {
  await browser?.close();
  vendor.closeAllConnections();
  vendor.close();
  server.closeAllConnections();
  server.close();
  await rm(home,{recursive:true,force:true,maxRetries:5});
}
}

if (serve) {
  origin = `http://127.0.0.1:${await listen(server,Number(process.argv[3] ?? "8096"))}`;
  console.log(`Vis hosted fixture: ${origin}/`);
} else await runTests();
