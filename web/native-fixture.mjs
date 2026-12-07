// Own one private native gateway. The browser never gets its control token.
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { cp, mkdir, readFile, realpath, utimes, writeFile } from "node:fs/promises";
import { createServer } from "node:http";
import { join, resolve } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { listen } from "./serve.mjs";

export async function nativeFixture(home, {binary, packages, runtime, endpoint, provider, model, fixtureMtime}) {
  home = await realpath(home);
  const state = join(home, "state"), user = join(home, "user"), workspace = join(home, "workspace");
  for (const dir of [state,user,workspace]) await mkdir(dir,{mode:0o700});
  assert.match(runtime,/^[a-z][a-z0-9-]*$/);
  if (packages) {
    await cp(join(packages,"runtimes"),join(state,"runtimes"),{recursive:true});
  }
  const fixture = join(workspace,"golden.txt");
  await writeFile(fixture,"Golden file.\n",{mode:0o600});
  if (fixtureMtime !== undefined) await utimes(fixture,fixtureMtime,fixtureMtime);
  const vendor = new URL(endpoint);
  assert.equal(vendor.protocol,"http:");
  assert.equal(vendor.hostname,"127.0.0.1");
  await writeFile(join(state,"config.yml"),`providers:
  - id: ${JSON.stringify(provider)}
    base_url: ${JSON.stringify(endpoint)}
    api_style: openai-compatible-chat
    api_key: browser-native-loopback
    models:
      - name: ${JSON.stringify(model)}
`,{mode:0o600});
  const probe = createServer();
  const port = await listen(probe,0);
  await new Promise(resolve => probe.close(resolve));
  assert.notEqual(port,7890);
  const base = `http://127.0.0.1:${port}`;
  const child = spawn(resolve(binary),["gateway","start","--host","127.0.0.1","--port",String(port),"--require-token"],{
    cwd:workspace,detached:process.platform!=="win32",env:{HOME:user,VIS_HOME:state,TMPDIR:home,PATH:process.env.PATH ?? "/usr/bin:/bin",
      VIS_NO_AUTO_INSTALL:"1",...(process.env.VIS_BROWSER_NATIVE_RESOURCES ? {VIS_GATEWAY_RESOURCES:resolve(process.env.VIS_BROWSER_NATIVE_RESOURCES)} : {}),...(process.platform==="win32" ? {SystemRoot:process.env.SystemRoot,USERPROFILE:user} : {})},
    stdio:["ignore","pipe","pipe"],
  });
  const exit = once(child,"close");
  // Retain a diagnostic tail but not the private token.
  let log = "";
  for (const stream of [child.stdout,child.stderr]) stream.on("data",chunk => {log = (log + chunk).slice(-2000);});
  let token, lease;
  async function close() {
    if (child.exitCode===null && child.signalCode===null) child.kill();
    if (await Promise.race([exit.then(()=>false,()=>false),sleep(6000,true,{ref:false})])) child.kill("SIGKILL");
    await exit.catch(()=>{});
  }
  async function request(path, method = "GET", body, {status, sdk = false, signal} = {}) {
    const bytes = Buffer.isBuffer(body);
    const reply = await fetch(base + path,{method,signal:signal ? AbortSignal.any([signal,AbortSignal.timeout(20000)]) : AbortSignal.timeout(20000),
      redirect:"error",headers:{authorization:`Bearer ${token}`,"x-vis-protocol":"23",
        ...(sdk ? {"x-vis-client-id":lease} : {}),
        ...(body===undefined ? {} : {"content-type":bytes ? "application/octet-stream" : "application/json"})},
      body:bytes || body===undefined ? body : JSON.stringify(body)});
    if (status !== undefined && reply.status !== status) {
      assert.fail(`${method} ${path}: expected ${status}, received ${reply.status}: ${await reply.text()}`);
    }
    return reply;
  }
  async function json(path, method, body, options) {
    const reply = await request(path,method,body,options);
    const result = await reply.json();
    assert.ok(reply.ok,JSON.stringify(result));
    return result;
  }
  try {
    for (let attempt=0;;attempt++) {
      try {
        token = (await readFile(join(state,"gateway.token"),"utf8")).trim();
        if ((await json("/readyz")).pid === child.pid) break;
      } catch {}
      assert.equal(child.exitCode,null,"The private native gateway exited.");
      assert.ok(attempt < 119,"The private native gateway did not become ready.");
      await sleep(100);
    }
    if (packages) {
      const registered = await json("/v1/clients","POST",{kind:"sdk",name:"hosted-fixture"});
      lease = registered.client_id;
      assert.ok(lease);
    }
    const sessions = new Map();
    function session(sid) {
      assert.match(sid,/^[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}$/);
      if (!sessions.has(sid)) {
        assert.ok(sessions.size < 16,"The fixture session limit was reached.");
        sessions.set(sid,json("/v1/sessions","POST",{root:workspace,runtime_id:runtime,title:"Remote fixture"})
          .then(row=>`/v1/sessions/${row.id}`));
      }
      return sessions.get(sid);
    }
    return { close, request, json, runtime, workspace, log:()=>log,
      async evaluate(sid,code,signal) {
        assert.ok(typeof code==="string" && code.length <= 2048);
        const path = await session(sid);
        return json(path + "/run","POST",{code},{signal});
      },
      async read(message) {
        const {op, session_id:sid, path, encoding, query, limit} = message;
        if (op === "runtimes") return json("/v1/runtimes");
        const route = await session(sid);
        if (op === "suggest") return json(route + "/suggest?" + new URLSearchParams({q:query,limit:String(limit)}));
        assert.ok(["read","read_text","list","stat","exists"].includes(op));
        assert.ok(typeof path==="string" && path.length <= 255 && !path.startsWith("/") && !path.includes("\\") &&
          !path.includes("\0") && !path.split("/").includes(".."));
        return json(`${route}/fs/actions/${op}`,"POST",{path,...(encoding ? {encoding} : {})},{sdk:true});
      },
    };
  } catch (error) {
    await close();
    if (log) console.error(log);
    throw error;
  }
}
