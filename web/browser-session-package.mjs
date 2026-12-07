// Run a real session package with a scripted provider. No vendor calls.
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { gunzipSync } from "node:zlib";
import { openBrowser } from "./chromium.mjs";
import { listen, serveDemo, serveFull } from "./serve.mjs";

const archive = process.env.VIS_BROWSER_SESSION_PACKAGE;
assert.ok(archive, "Set VIS_BROWSER_SESSION_PACKAGE to the staged USTAR archive.");
const bytes = await readFile(archive);
const digest = createHash("sha256").update(bytes).digest("hex");
const deadlineMs = Number(process.env.VIS_BROWSER_PACKAGE_DEADLINE_MS ?? 300_000);
const token = "fixture-session-package";
const model = "fixture-chat";
const cases = {
  "Print and return": ["print('first', 6 * 7)\n{'answer': 42}"],
  "Keep block state": ["shared = 39\nprint('set shared')", "shared += 3\nprint('shared', shared)", "print('still shared', shared)"],
  "Keep turn state": ["print('prior turn', shared)"],
  "Open a clean session": ["print('isolated', 'shared' not in globals())"],
  "Use a fresh worker": ["print('expired', 'shared' not in globals())"],
  "Call the host": ["from blockether import vis\nanswer = vis.hitl.ask('Choose a value', {'type':'plaintext', 'name':'value', 'label':'Value'})\nprint('host answered', answer.values['value'])"],
  "Cancel a block": ["while True: pass"],
  "Work with files": ["session_write('work.txt', 'first\\nsecond\\n'); print(show('work.txt'))",
    "print(edit('work.txt', 'second', 'last')); print(ls(as_paths=True)); print(grep(query='last'))"],
  "Use an inline View": ["opened = session_live({'op':'open','view':{'placement':'inline','title':'Browser inline','nodes':[{'type':'plaintext','name':'name','label':'Name'}]}})\nprint('inline opened', opened)"],
  "Close an inline View": ["closed = session_live({'op':'close','view_id':opened['view_id'],'ending':{'reason':'completed'}})\nprint('inline closed', closed)"],
  "Publish Activity and an attachment": ["print('Activity published', activity_publish({'headline':'Fixture Activity','summary':'Test','content':[]}))\nfile = attach(b'content', filename='proof.txt', media_type='text/plain')\nprint('attachment read', read_attachment(file) == b'content')\nprint('attachment listed', bool(list_attachments('proof.txt')))"],
  "Read a saved attachment": ["print('attachment persisted', read_attachment('proof.txt') == b'content')"],
  "Read saved files": ["print(show('work.txt')); print('interpreter restarted', 'shared' not in globals())"],
  "Keep files private": ["print('workspace empty', ls(as_paths=True) == [])"],
  "Read session context": ["print('session read', session_read()['id'] == session.id)\nprint('setting read', isinstance(session_setting('council'), bool))\ntry:\n    session_setting('token')\nexcept Exception as error:\n    print('setting refused', 'unknown-setting' in str(error))"],
  "Read Council context": ["print('Council read', await council.threads() is not None)\ntry:\n    await council.threads(group_id='not-this-group')\nexcept Exception as error:\n    print('Council refused', 'group-not-found' in str(error))"],
  "Reject paths outside the workspace": ["try:\n    session_write('../outside', 'wrong')\nexcept Exception as error:\n    print('refused', 'invalid-request' in str(error))"],
};
const sdkTests = process.env.VIS_BROWSER_PACKAGE_SDK_TESTS === "1";
const engineTests = process.env.VIS_BROWSER_PACKAGE_ENGINE_TESTS === "1";
const eventDeadlineMs = sdkTests ? 180_000 : engineTests ? 110_000 : 75_000;
const enginePart = process.env.VIS_BROWSER_PACKAGE_ENGINE_PART;
assert.ok(!enginePart || ["test_engine", "test_local"].includes(enginePart));
if (sdkTests || engineTests) {
  const args = enginePart ? `, init_globals={"TEST_PART":${JSON.stringify(enginePart)}}` : "";
  cases["Check the SDK"] = [`import runpy; runpy.run_path('/vis/sdk/_test/run.py'${args})\nNone`];
}
const providerVisits = new Map(), providerErrors = [];
let packageRequests = 0;
const provider = createServer((req, res) => {
  void (async () => {
    res.setHeader("Access-Control-Allow-Origin", "*");
    res.setHeader("Access-Control-Allow-Headers", "authorization,content-type");
    res.setHeader("Access-Control-Allow-Methods", "POST");
    if (req.method === "OPTIONS") { res.writeHead(204).end(); return; }
    assert.equal(req.method, "POST");
    assert.equal(req.url, "/v1/chat/completions");
    const chunks = [];
    for await (const chunk of req) chunks.push(chunk);
    const body = JSON.parse(Buffer.concat(chunks));
    const lastUser = body.messages.findLastIndex(row => row.role === "user");
    const name = body.messages[lastUser]?.content;
    assert.ok(Object.hasOwn(cases, name), JSON.stringify(name));
    const done = body.messages.slice(lastUser + 1).filter(row => row.role === "tool");
    providerVisits.set(name, done.map(row => row.content));
    const program = cases[name][done.length];
    const send = (delta, finish_reason) => res.write(`data: ${JSON.stringify({ model,
      choices: [{ index: 0, delta, finish_reason }] })}\n\n`);
    res.writeHead(200, { "content-type": "text/event-stream" });
    if (program) {
      const tool = body.tools.find(row => row.function.name === "py3");
      assert.ok(tool);
      if (!done.length) send({ content: "I will use the session tool." }, null);
      send({ tool_calls: [{ index: 0, id: `call_${lastUser}_${done.length}`, type: "function",
        function: { name: tool.function.name, arguments: JSON.stringify({ code: program }) } }] }, "tool_calls");
    } else send({ content: `Finished: ${name}` }, "stop");
    res.end("data: [DONE]\n\n");
  })().catch(error => { providerErrors.push(error); res.destroy(error); });
});
const full = process.env.VIS_BROWSER_EDITION === "full";
const server = createServer((req, res) => {
  if (req.url === "/fixture.html") res.writeHead(200, { "content-type": "text/html" }).end("<!doctype html><title>Runtime fixture</title><body></body>");
  else if (req.url === "/session.tar") {
    packageRequests++;
    res.writeHead(200, { "content-type": "application/x-tar" }).end(bytes);
  } else (full ? serveFull : serveDemo)(req, res);
});

const home = await mkdtemp(join(tmpdir(), "vis-browser-session-"));
let browser;
try {
  const origin = `http://127.0.0.1:${await listen(server, 0)}`;
  const endpoint = `http://127.0.0.1:${await listen(provider, 0)}/v1`;
  browser = await openBrowser(home, origin + "/fixture.html");
  const page = (source, timeout) => browser.evaluate(`(async () => { ${source} })()`, false, timeout);
  assert.equal(packageRequests, 0);
  const launch = () => page(`
    const { inspectRuntimePackage, launchRuntimePackage } = await import('/runtime-package.js');
    const { start } = await import('/page.js');
    const archive = await fetch('/session.tar').then(response => response.blob());
    const checked = await inspectRuntimePackage(archive);
    if (checked.digest !== ${JSON.stringify(digest)}) throw new Error('Review digest mismatch.');
    let profile;
    try { profile = await launchRuntimePackage(archive, checked.digest, { deadlineMs: ${deadlineMs} }); }
    catch (error) { return { code: error.code, feature: error.feature }; }
    window.runtime = profile;
    window.call = async (path, method, data) => {
      const response = await fetch(path, { method, signal: AbortSignal.timeout(20000),
        headers: { authorization: ${JSON.stringify("Bearer " + token)}, 'x-vis-protocol': '24', 'content-type': 'application/json' },
        body: data === undefined ? undefined : JSON.stringify(data) });
      return [response.status, await response.json()];
    };
    window.events = async (sid, turn, until) => {
      const events = [];
      let reader;
      try {
        const response = await fetch('/v1/events?sids=' + sid + '&replay=full', { signal: AbortSignal.timeout(${eventDeadlineMs}),
          headers: { authorization: ${JSON.stringify("Bearer " + token)}, 'x-vis-protocol': '24', accept: 'text/event-stream' } });
        reader = response.body.pipeThrough(new TextDecoderStream()).getReader();
        let buffer = '';
        for (;;) {
          const { value, done } = await reader.read();
          if (done) throw new Error('The turn did not settle.');
          buffer += value;
          let at;
          while ((at = buffer.indexOf('\\n\\n')) >= 0) {
            const message = buffer.slice(0, at).split('\\n').find(line => line.startsWith('data: '));
            buffer = buffer.slice(at + 2);
            if (!message) continue;
            const event = JSON.parse(message.slice(6));
            if (event.turn_id !== turn) continue;
            events.push(event);
            if (until ? event.type === until : ['turn.completed','turn.failed','turn.cancelled'].includes(event.type)) return events;
          }
        }
      } catch (error) { return { error: String(error), events }; } finally { await reader?.cancel().catch(() => {}); }
    };
    await start(${JSON.stringify(token)}, true, { id:'fixture', style:'chat', key:'fixture', model:${JSON.stringify(model)},
      endpoint:${JSON.stringify(endpoint)}, runtime: profile.runtime }, profile.port);
    return { runtime: checked.descriptor.id };
  `);
  const launched = await launch();
  assert.equal(packageRequests, 1, "Load the package only on demand.");
  if (launched.code) {
    assert.equal(process.env.VIS_BROWSER_EXPECT_JSPI, "0", `${browser.version}: the package must run: ${JSON.stringify(launched)}`);
    assert.deepEqual(launched, { code: "runtime-unavailable", feature: "wasm-jspi" });
    assert.equal(providerVisits.size, 0);
    console.log(`${browser.version}: runtime-unavailable (wasm-jspi); no provider call`);
  } else {
    assert.notEqual(process.env.VIS_BROWSER_EXPECT_JSPI, "0", `${browser.version} now supports JSPI.`);
    const js = (name, ...args) => page(`return ${name}(${args.map(arg => JSON.stringify(arg)).join(",")});`, eventDeadlineMs + 5_000);
    const [status, session] = await js("call", "/v1/sessions", "POST", { runtime_id: launched.runtime });
    assert.equal(status, 201, JSON.stringify(session));
    const root = `/v1/sessions/${session.id}`;
    async function startTurn(request, sid = session.id) {
      const [accepted, turn] = await js("call", `/v1/sessions/${sid}/turns`, "POST", { request });
      assert.equal(accepted, 202, JSON.stringify(turn));
      return turn.turn_id;
    }
    async function finish(id, name, printed, sid = session.id) {
      const events = await js("events", sid, id);
      assert.ok(Array.isArray(events), JSON.stringify({ events, provider: [...providerVisits], errors: providerErrors.map(String) }).slice(-5500));
      const last = events.at(-1);
      assert.equal(last.type, "turn.completed", JSON.stringify({ events, errors: providerErrors.map(String) }).slice(-6000));
      assert.match(JSON.stringify(last), new RegExp(`Finished: ${name}`));
      for (const text of printed) assert.ok(providerVisits.get(name).some(content => content.includes(text)), JSON.stringify([...providerVisits]));
      return events;
    }
    if (engineTests) {
      await finish(await startTurn("Print and return"), "Print and return", ["first 42"]);
      const name = "Check the SDK";
      const events = await finish(await startTurn(name), name, ["VIS SDK engine check:"]);
      const stdout = events.filter(row => row.type === "block.output").map(row => row.stdout).join("");
      const output = /VIS SDK engine check: ([A-Za-z0-9+/=]+)/.exec(stdout);
      assert.ok(output, "The unchanged engine suite did not report results.");
      const report = JSON.parse(gunzipSync(Buffer.from(output[1], "base64")));
      assert.equal(report.outcomes.length, enginePart ? 32 : 64);
      console.log(`${browser.version} ${full ? "full" : "micro"} SDK engine suite: ${JSON.stringify(report)}`);
    } else {
      const first = await finish(await startTurn("Print and return"), "Print and return", ["first 42"]);
      assert.ok(first.some(event => event.type === "block.output" && event.stdout?.includes("first 42")), JSON.stringify(first));
      await finish(await startTurn("Keep block state"), "Keep block state", ["set shared", "shared 42", "still shared 42"]);
      await finish(await startTurn("Keep turn state"), "Keep turn state", ["prior turn 42"]);
      const [created, other] = await js("call", "/v1/sessions", "POST", { runtime_id: launched.runtime });
      assert.equal(created, 201, JSON.stringify(other));
      await finish(await startTurn("Open a clean session", other.id), "Open a clean session", ["isolated True"], other.id);
      if (process.env.VIS_BROWSER_PACKAGE_DEADLINE_MS) {
        await sleep(deadlineMs + 500);
        await finish(await startTurn("Use a fresh worker"), "Use a fresh worker", ["expired True"]);
      }
      const asking = await startTurn("Call the host");
      let input;
      const inputDeadline = Date.now() + 65_000;
      while (!input && Date.now() < inputDeadline) {
        const [, views] = await js("call", root + "/views/input", "GET");
        input = views.requests?.[0];
        if (!input) await sleep(250);
      }
      if (!input) {
        const events = await js("events", session.id, asking);
        assert.fail(`The unchanged SDK did not open an input View: ${JSON.stringify(events).slice(-6000)}`);
      }
      const [submitted, answer] = await js("call", root + `/views/${input.id}/actions`, "POST", { action: "submit", values: { value: "fixture" } });
      assert.equal(submitted, 200, JSON.stringify(answer));
      await finish(asking, "Call the host", ["host answered fixture"]);
      const busy = await startTurn("Cancel a block");
      const running = await js("events", session.id, busy, "block.started");
      assert.ok(Array.isArray(running), JSON.stringify(running));
      assert.equal(running.at(-1).type, "block.started");
      await sleep(400);
      assert.equal((await js("call", root + `/turns/${busy}/cancel`, "POST"))[0], 202);
      const cancelled = await js("events", session.id, busy);
      assert.ok(Array.isArray(cancelled), JSON.stringify(cancelled));
      assert.equal(cancelled.at(-1).type, "turn.cancelled", JSON.stringify(cancelled));
      if (sdkTests) {
        const name = "Check the SDK";
        await finish(await startTurn(name), name, ["VIS SDK check complete"]);
        const count = /\b([1-9]\d*) passed\b/.exec(providerVisits.get(name).join("\n"));
        assert.ok(count, "The SDK runner did not report passing tests.");
        console.log(`Unchanged SDK tests: ${count[1]} passed`);
      }
      if (process.env.VIS_BROWSER_PACKAGE_VIEWS === "1") {
        const activity = await finish(await startTurn("Publish Activity and an attachment"), "Publish Activity and an attachment", ["Activity published True", "attachment read True", "attachment listed True"]);
        assert.ok(activity.some(row => row.type === "block.activity" && row.activity?.rows?.some(item => item.presentation?.headline === "Fixture Activity")), JSON.stringify(activity).slice(-2000));
        await finish(await startTurn("Read a saved attachment"), "Read a saved attachment", ["attachment persisted True"]);
        await finish(await startTurn("Use an inline View"), "Use an inline View", ["inline opened"]);
        await finish(await startTurn("Close an inline View"), "Close an inline View", ["inline closed"]);
      }
      if (process.env.VIS_BROWSER_PACKAGE_WORKSPACE === "1") {
        await finish(await startTurn("Read session context"), "Read session context", ["session read True", "setting read True", "setting refused True"]);
        const [createdTeam, team] = await js("call", "/v1/sessions", "POST", { runtime_id: launched.runtime, root: "/team" });
        assert.equal(createdTeam, 201, JSON.stringify(team));
        await finish(await startTurn("Read Council context", team.id), "Read Council context", ["Council read True", "Council refused True"], team.id);
        await finish(await startTurn("Work with files"), "Work with files", ["2│ second", "2│ last", "work.txt:2: last"]);
        await finish(await startTurn("Keep files private", other.id), "Keep files private", ["workspace empty True"], other.id);
        await finish(await startTurn("Reject paths outside the workspace"), "Reject paths outside the workspace", ["refused True"]);
        await page("runtime.close();");
        await browser.restartWorker();
        assert.deepEqual(await launch(), launched);
        await finish(await startTurn("Read saved files"), "Read saved files", ["2│ last", "interpreter restarted True"]);
        console.log("Workspace write, show, edit, list, grep, session scope, path refusal and reload passed");
      }
    }
    await page("runtime.close();");
    assert.deepEqual(providerErrors, []);
    if (!engineTests) console.log(`${browser.version} ${full ? "full" : "micro"}: reviewed package, tool output, isolated session state, SDK host call and cancel`);
  }
} finally {
  await browser?.close();
  provider.closeAllConnections();
  provider.close();
  server.closeAllConnections();
  server.close();
  await rm(home, { recursive: true, force: true, maxRetries: 5 });
}
