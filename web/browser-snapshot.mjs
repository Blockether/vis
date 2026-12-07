// Use the public VISSNAP API on a native gateway and the browser worker.
import assert from "node:assert/strict";
import {execFileSync, spawn} from "node:child_process";
import {once} from "node:events";
import {cp, mkdir, mkdtemp, readFile, rm, writeFile} from "node:fs/promises";
import {createServer} from "node:http";
import {tmpdir} from "node:os";
import {join, resolve} from "node:path";
import {setTimeout as sleep} from "node:timers/promises";
import {openBrowser} from "./chromium.mjs";
import {listen, serveDemo} from "./serve.mjs";

const native = resolve(process.argv[2] ?? "target/release/vis-micro");
let {VIS_BROWSER_RUNTIME_PACKAGES:packages,VIS_BROWSER_NATIVE_RESOURCES:resources} = process.env;
if (!packages || !resources) {
  const [packageHome,resourceHome] = execFileSync("bin/golden",["stage","--paths"],{encoding:"utf8"}).trimEnd().split("\n");
  packages ||= packageHome;
  resources ||= resourceHome;
}
assert.ok(packages && resources,"Run bin/golden stage before the snapshot check.");
const title = "Snapshot round trip";
const prompt = "Store one fixture attachment.";
const answer = "Saved fixture answer.";
const content = Buffer.from("Round-trip file bytes.");
const token = "browser-snapshot-loopback-fixture";
const home = await mkdtemp(join(tmpdir(), "vis-snapshot-"));
const state = join(home, "state");
const user = join(home, "user");
const server = createServer(serveDemo);
const provider = createServer((req, res) => {
  if (req.method !== "POST" || req.url !== "/v1/chat/completions") return res.writeHead(404).end();
  req.resume();
  req.on("end", () => {
    const reply = {model:"fixture",choices:[{index:0,delta:{content:answer},finish_reason:"stop"}]};
    res.writeHead(200,{"content-type":"text/event-stream"}).end(`data: ${JSON.stringify(reply)}\n\ndata: [DONE]\n\n`);
  });
});
let child, childExit, browser;
let nativeLog = "";
try {
  await mkdir(state, {mode:0o700});
  await mkdir(user, {mode:0o700});
  await cp(join(packages,"runtimes"),join(state,"runtimes"),{recursive:true});
  const providerPort = await listen(provider, 0);
  await writeFile(join(state,"config.yml"),`providers:
  - id: fixture
    base_url: http://127.0.0.1:${providerPort}/v1
    api_style: openai-compatible-chat
    api_key: browser-snapshot-loopback-fixture
    models:
      - name: fixture
`);
  const probe = createServer();
  const port = await listen(probe, 0);
  await new Promise(resolve => probe.close(resolve));
  assert.notEqual(port,7890);
  const base = `http://127.0.0.1:${port}`;
  child = spawn(native, ["gateway","start","--host","127.0.0.1","--port",String(port),"--require-token"], {
    cwd:home,env:{HOME:user,VIS_HOME:state,TMPDIR:home,PATH:process.env.PATH ?? "/usr/bin:/bin",
      VIS_NO_AUTO_INSTALL:"1",VIS_GATEWAY_RESOURCES:resolve(resources),...(process.platform==="win32" ? {SystemRoot:process.env.SystemRoot,USERPROFILE:user} : {})},
    stdio:["ignore","pipe","pipe"],
  });
  for (const stream of [child.stdout,child.stderr]) stream.on("data", chunk => { nativeLog = (nativeLog + chunk).slice(-2000); });
  childExit = once(child, "close");
  let secret;
  for (let attempt=0;attempt<120;attempt++) {
    try {
      secret = (await readFile(join(state,"gateway.token"),"utf8")).trim();
      const ready = await fetch(`${base}/readyz`,{headers:{authorization:`Bearer ${secret}`},signal:AbortSignal.timeout(1000)});
      if (ready.ok && (await ready.json()).pid === child.pid) break;
    } catch {}
    assert.equal(child.exitCode,null,"The fixture gateway exited.");
    assert.ok(attempt < 119,"The fixture gateway did not become ready.");
    await sleep(100);
  }
  const request = async (path, method, data, status) => {
    const bytes = Buffer.isBuffer(data);
    const response = await fetch(`${base}${path}`,{method,signal:AbortSignal.timeout(15000),headers:{
      authorization:`Bearer ${secret}`,"x-vis-protocol":"23",
      ...(data===undefined ? {} : {"content-type":bytes ? "application/octet-stream" : "application/json"}),
    },body:bytes || data===undefined ? data : JSON.stringify(data)});
    if (status !== undefined && response.status !== status) {
      assert.fail(`${method} ${path}: expected ${status}, received ${response.status}: ${await response.text()}`);
    }
    return response;
  };
  const source = await (await request("/v1/sessions","POST",{root:home,title},201)).json();
  const turns = `/v1/sessions/${source.id}/turns`;
  const admitted = await request(turns,"POST",{request:prompt,attachments:[{
    filename:"snapshot-fixture.txt",media_type:"text/plain",base64:content.toString("base64"),
  }]},202);
  const tid = (await admitted.json()).turn_id;
  for (let attempt=0; attempt<100; attempt++) {
    const detail = await (await request(`${turns}/${tid}`,"GET",undefined,200)).json();
    if (detail.status === "completed") break;
    assert.equal(detail.status,"streaming",JSON.stringify(detail));
    assert.ok(attempt < 99,"The fixture turn did not complete.");
    await sleep(100);
  }
  const bytes = Buffer.from(await (await request(`/v1/sessions/${source.id}/snapshot`,"GET",undefined,200)).arrayBuffer());
  assert.equal(bytes.subarray(0,8).toString(),"VISSNAP\0");
  assert.equal(bytes.readUInt32BE(8),3);

  const origin = `http://127.0.0.1:${await listen(server,0)}`;
  browser = await openBrowser(home, `${origin}/`);
  const {fresh, exported} = await browser.evaluate(`(async () => {
    await import('/page.js').then(m=>m.start(${JSON.stringify(token)},true));
    const headers = {authorization:'Bearer ${token}','x-vis-protocol':'23'};
    const call = (path, method='GET', body) => fetch(path,{method,signal:AbortSignal.timeout(12000),
      headers:{...headers,...(body===undefined ? {} : {'content-type':'application/octet-stream'})},body});
    const bytes = Uint8Array.fromBase64(${JSON.stringify(bytes.toString("base64"))});
    const broken = bytes.slice();
    broken[broken.length-1] ^= 1;
    const route = '/v1/sessions/actions/import?key=round-trip';
    const refused = await call(route,'POST',broken);
    const error = await refused.json();
    if(refused.status!==400 || error.error.type!=='session/invalid-snapshot') throw new Error(JSON.stringify(error));
    const imported = await call(route,'POST',bytes);
    const fresh = await imported.json();
    if(imported.status!==201 || !fresh.id || fresh.id===${JSON.stringify(source.id)}) throw new Error(JSON.stringify(fresh));
    const replay = await call(route,'POST',bytes);
    if(replay.status!==201 || (await replay.json()).id!==fresh.id) throw new Error('Import key did not reuse the session.');
    const history = await (await call('/v1/sessions/'+fresh.id+'/transcript')).json();
    if(history.turns.length!==1 || history.turns[0].turn_id===${JSON.stringify(tid)} ||
       !JSON.stringify(history.turns[0]).includes(${JSON.stringify(answer)})) throw new Error(JSON.stringify(history));
    const result = await call('/v1/sessions/'+fresh.id+'/snapshot');
    if(result.status!==200) throw new Error(await result.text());
    return {fresh,exported:new Uint8Array(await result.arrayBuffer()).toBase64()};
  })()`);
  const back = await (await request(`/v1/sessions/actions/import?key=from-browser&root=${encodeURIComponent(home)}`,"POST",Buffer.from(exported,"base64"),201)).json();
  assert.equal(back.title,title);
  assert.notEqual(back.id,source.id);
  assert.notEqual(back.id,fresh.id);
  const landed = await (await request(`/v1/sessions/${back.id}/transcript`,"GET",undefined,200)).json();
  assert.equal(landed.turns.length,1);
  const [last] = landed.turns;
  assert.equal(last.status,"done");
  assert.equal(last.request,prompt);
  assert.ok(JSON.stringify(last.content).includes(answer));
  const paths = `/v1/sessions/${back.id}/turns/${last.turn_id}/attachments`;
  const {attachments} = await (await request(paths,"GET",undefined,200)).json();
  assert.equal(attachments.length,1);
  const attachment = await request(`${paths}/${attachments[0].id}`,"GET",undefined,200);
  assert.deepEqual(Buffer.from(await attachment.arrayBuffer()),content);
  console.log(`${browser.version}: native → browser → native VISSNAP v3 preserves the turn, output and attachment bytes; import key replay and corrupt digest checked`);
} catch (error) {
  if (nativeLog) console.error(nativeLog);
  throw error;
} finally {
  await browser?.close();
  for (const host of [provider,server]) { host.closeAllConnections(); host.close(); }
  if (child?.exitCode===null && child.signalCode===null) child.kill();
  if (childExit) {
    if (await Promise.race([childExit.then(()=>false,()=>false),sleep(6000,true,{ref:false})])) child.kill("SIGKILL");
    await childExit.catch(()=>{});
  }
  await rm(home,{recursive:true,force:true,maxRetries:5});
}
