// Use the full production build at a private origin and browser profile.
import assert from "node:assert/strict";
import { createHash, randomUUID } from "node:crypto";
import { access, mkdtemp, readFile, rm } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { openBrowser } from "./chromium.mjs";
import { listen, serveFull } from "./serve.mjs";
import { hostingPolicy } from "./hosting-policy.mjs";

const testWav = process.env.VIS_WEB_PARAKEET_WAV;
const only = process.env.VIS_WEB_INFERENCE_TEST_MODEL || undefined;
// Serve the fixture worker from the same origin; the policy does not allow blob workers.
const damageModel = `onmessage = async ({ data }) => {
  try {
    const root = await navigator.storage.getDirectory();
    const dir = await root.getDirectoryHandle("vis-inference-v1");
    const file = await dir.getFileHandle(data);
    const access = await file.createSyncAccessHandle();
    try {
      const byte = new Uint8Array(1);
      if (access.read(byte, { at: 0 }) !== 1) throw new Error("Missing cached model file");
      byte[0] ^= 1;
      if (access.write(byte, { at: 0 }) !== 1) throw new Error("Could not change cached model file");
      access.flush();
    } finally { access.close(); }
    postMessage("done");
  } catch (error) { postMessage(error.message); }
};`;
const models = {
  laya: "laya-typed-decisions",
  piper: "piper-en_US-kristin-medium",
  parakeet: "parakeet-tdt-0.6b-v3-int8",
  pocket: "pocket-tts-int8",
  vibevoice: "vibevoice-realtime-0.5b-int8",
};
const wanted = Object.keys(models).filter(model => only ? only === model : model !== "vibevoice");
assert.ok(wanted.length, "Select laya, piper, parakeet, pocket, or vibevoice.");
const packs = wanted.flatMap(model => model === "pocket" ? [models.pocket, "pocket-voice-clips"] : [models[model]]);
function unavailable() {
  console.error(only === "vibevoice" ? "SKIP: Set VIS_WEB_MODEL_FILES to the pinned VibeVoice files."
    : "SKIP: Stage browser models and set VIS_WEB_PARAKEET_WAV to the pinned Parakeet example WAV.");
  process.exitCode = 77;
}
const exists = path => path ? access(path).then(() => true, () => false) : false;
if (process.argv[2] === "--check-inputs") {
  const root = process.env.VIS_WEB_MODEL_ARCHIVES;
  const files = process.env.VIS_WEB_MODEL_FILES;
  const catalog = JSON.parse(await readFile(new URL("../crates/inference/vis-inference-catalog/speech-manifest.json", import.meta.url)));
  const laya = JSON.parse(await readFile(new URL("../crates/inference/vis-inference-catalog/decisions-manifest.json", import.meta.url)))
    .find(row => row.id === models.laya).artifacts["inference-int8"];
  const statuses = await Promise.all(packs.map(async id => {
    if (id === models.laya) return root && exists(join(root, laya.sha256));
    const sources = catalog.find(row => row.id === id).sources;
    if (id === models.vibevoice) return files && (await Promise.all(sources[0].files.map(pin => exists(join(files, pin.sha256))))).every(Boolean);
    return root && (await Promise.all(sources.filter(source => source.kind === "archive").map(source => exists(join(root, source.sha256))))).some(Boolean);
  }));
  if (!statuses.every(Boolean) || wanted.includes("parakeet") && !await exists(testWav)) unavailable();
} else {
  const manifest = JSON.parse(await readFile(new URL("../target/web-full/inference/manifest.json", import.meta.url)));
  if (!packs.every(id => manifest.packs[id]) || wanted.includes("parakeet") && !await exists(testWav)) unavailable();
  else await test(manifest);
}

async function test(manifest) {
  const golden = async name => JSON.parse(await readFile(new URL(`../tests/golden/${name}.json`, import.meta.url)));
  const decision = (await golden("cover-decision-local")).exchanges[0];
  const training = (await golden("cover-decision-training")).exchanges;
  const media = (await golden("cover-media-local")).exchanges;
  const modelSet = (await golden("cover-media-models")).exchanges;
  const sets = text => text.split("\n").filter(line => line && !line.startsWith("#"));
  const required = sets(await readFile(new URL("REQUIRED-FULL", import.meta.url), "utf8")).map(line => line.split(/\s+/));
  const nativeRequired = sets(await readFile(new URL("../tests/golden/REQUIRED-FULL", import.meta.url), "utf8"));
  assert.deepEqual(required.map(([name]) => name).sort(), nativeRequired.sort());
  assert.deepEqual(required.filter(([, mode]) => mode === "body").map(([name]) => name).sort(), ["cover-media-local", "cover-media-models"]);
  assert.equal(required.find(([name]) => name === "cover-decision-local")?.[1], "ort-wasm");
  assert.equal(required.find(([name]) => name === "cover-decision-training")?.[1], "unavailable");
  assert.equal(required.find(([name]) => name === "read-populated-media")?.[1], "partial");
  const live = (await golden("cover-voice-live")).exchanges;
  const populatedMedia = (await golden("read-populated-media")).exchanges;
  const wav = wanted.includes("parakeet") && await readFile(testWav);
  if (wav) assert.equal(createHash("sha256").update(wav).digest("hex"), "148b936b43ce7c546a866e64da059f0458aee2d65e617f16e9d94f06e8d99ed6");
  const requests = new Map();
  let badFile;
  const server = createServer((req, res) => {
    res.setHeader("Content-Security-Policy", hostingPolicy);
    requests.set(req.url, (requests.get(req.url) ?? 0) + 1);
    if (req.url === "/fixture-damage.js") {
      res.writeHead(200, { "Content-Type": "text/javascript" }).end(damageModel);
    } else if (req.url === "/fixture.wav" && wav) {
      res.writeHead(200, { "Content-Type": "audio/wav", "Content-Length": wav.length });
      res.end(wav);
    } else if (req.url === badFile?.path) {
      res.writeHead(200, { "Content-Type": "application/octet-stream", "Content-Length": badFile.bytes.length });
      res.end(badFile.bytes);
    } else void serveFull(req, res);
  });
  const home = await mkdtemp(join(tmpdir(), "vis-web-inference-"));
  let browser;
  const token = randomUUID();
  try {
    const port = await listen(server, 0);
    browser = await openBrowser(home, `http://127.0.0.1:${port}/`);
    const boot = () => browser.evaluate(`(async () => {
      window.call = (path, method = "GET", body, mime = "application/json", auth = true) => fetch(path, {
        method, headers: { ...(auth ? {authorization: ${JSON.stringify(`Bearer ${token}`)}} : {}),
          "x-vis-protocol": "24", "content-type": mime }, cache: "no-store", body: body === undefined ? undefined :
          mime === "application/json" ? JSON.stringify(body) : body,
      });
      window.reply = async (...args) => { const result = await call(...args); return [result.status, await result.json()]; };
      window.boot = () => import("/page.js").then(m => m.start(${JSON.stringify(token)}, true, {
        id: "fixture", endpoint: new URL("/fixture-provider", location.href).href, style: "chat", model: "fixture-chat", key: "fixture",
      }));
      await boot();
    })()`);
    await boot();
    const before = [...requests.keys()].filter(path => /^\/inference\/(?:ort|models)|^\/inference-worker/.test(path));
    assert.deepEqual(before, [], "The boot must not request the Worker, engine or model files.");
    const json = (...args) => browser.evaluate(`reply(...${JSON.stringify(args)})`);
    const status = await browser.evaluate(`call("/v1/speech/model", "GET", undefined, "application/json", false).then(r => r.status)`);
    assert.equal(status, 401);
    for (const verb of ["GET", "POST"]) {
      const qwen = (await json("/v1/speech/model?engine=qwen3-tts-local", verb))[1];
      assert.equal(qwen.status, "unavailable");
      assert.match(qwen.reason, /did not load in five minutes on Chrome WebGPU/);
      const asr = (await json("/v1/voice/model?engine=vibevoice-asr-local", verb))[1];
      assert.equal(asr.status, "unavailable");
      assert.match(asr.reason, /4 GiB browser Wasm memory limit/);
    }
    const startTraining = training[0].request;
    const [trainingCode, trainingReply] = await json(startTraining.path, startTraining.method, startTraining.body);
    assert.equal(trainingCode, 503);
    assert.equal(trainingReply.error.reason, "training-unavailable");
    const stopTraining = training[1].request;
    const [stopCode, stopReply] = await json(stopTraining.path.replace("${job}", randomUUID()), stopTraining.method);
    assert.equal(stopCode, 404);
    assert.equal(stopReply.error.type, "unknown-job");
    assert.equal(requests.has("/inference-worker.js"), false);
    async function reopen() {
      if (process.env.VIS_BROWSER === "firefox") {
        await browser.evaluate(`navigator.serviceWorker.getRegistration().then(r => r?.unregister())`);
      }
      await browser.close();
      browser = await openBrowser(home, `http://127.0.0.1:${port}/`);
      await boot();
    }
    const registry = "/v1/decisions/models/laya-typed-decisions";
    if (wanted.includes("laya")) {
      const model = state => ({ installed: true, residency: state });
      const [registryStatus, cold] = await json(registry);
      assert.equal(registryStatus, 200);
      assert.deepEqual(cold.variants.int8, model("cold"));
      assert.equal(requests.has("/inference-worker.js"), false);
      const args = ["/v1/systemone", "POST", decision.request.body];
      const infer = () => browser.evaluate(`call(...${JSON.stringify(args)}).then(async r => [r.status, await r.text()])`);
      const [code, first] = await infer();
      assert.equal(code, decision.response.status, first);
      assert.deepEqual(await infer(), [code, first], "Repeated decisions must return the same bytes.");
      const wire = JSON.parse(first);
      const shape = value => value !== null && typeof value === "object"
        ? Object.fromEntries(Object.entries(value).map(([key, child]) => [key, shape(child)])) : typeof value;
      assert.deepEqual(shape(wire), shape(decision.response.body.json));
      assert.deepEqual(Object.keys(wire.answers.weather.probabilities).sort(), ["rainy", "sunny"]);
      const expected = JSON.parse(await readFile(new URL("fixtures/laya-ort-wasm.json", import.meta.url)));
      assert.deepEqual(wire, expected);
      assert.deepEqual((await json(registry))[1].variants.int8, model("ready"));
      const [fp32, missing] = await json("/v1/systemone", "POST", { ...decision.request.body, precision: "fp32" });
      assert.equal(fp32, 409);
      assert.equal(missing.error.reason, "model-not-installed");
      console.log(`${browser.version}: Laya ORT Wasm fixture matched; response bytes repeat`);
    }
    const [newStatus, created] = await json("/v1/sessions?include=resume", "POST", {
      ...live[0].request.body, root: "/workspace", idempotency_key: `tui:${randomUUID()}`,
    });
    assert.equal(newStatus, 201, JSON.stringify(created));
    const sid = created.id ?? created.session?.id;
    assert.equal(typeof sid, "string");
    const [liveStatus, voice] = await json(`/v1/sessions/${sid}/voice/live`, "POST", { ...live[1].request.body, client_id: randomUUID() });
    assert.equal(liveStatus, 425);
    assert.equal(voice.error.type, "engines_not_ready");
    const missingLease = `/v1/sessions/${sid}/voice/live/${randomUUID()}`;
    for (const verb of ["GET", "DELETE"]) {
      const [code, missing] = await json(missingLease, verb);
      assert.equal(code, 404);
      assert.equal(missing.error.type, "voice-not-found");
    }

    const route = request => request.path.replace("${session}", sid) + (request.query ? `?${request.query}` : "");
    const modelRoute = index => route(modelSet[index].request);
    // Check native missing-resource bodies here without a scripted provider.
    for (const index of [14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 26, 28, 29, 30, 31, 32]) {
      const { request, response } = populatedMedia[index];
      const [code, body] = await json(route(request), request.method);
      const job = request.path.match(/jobs\/([^/]+)/)?.[1];
      if (job && body.error?.job_id === job) body.error.job_id = "<uuid-8>";
      assert.deepEqual([code, body], [response.status, response.body.json], request.path);
    }
    console.log(`${browser.version}: 16 populated-media error responses match`);
    async function mediaJob(index) {
      const { request, response } = media[index];
      const path = route(request);
      const [code, job] = !request.body_base64 ? await json(path, request.method, request.body)
        : await browser.evaluate(`reply(${JSON.stringify(path)}, "POST",
          Uint8Array.from(atob(${JSON.stringify(request.body_base64)}), c => c.charCodeAt(0)), "audio/wav")`);
      assert.equal(code, response.status, JSON.stringify(job));
      assert.match(job.id, /^vj_[a-f0-9]{32}$/);
      assert.equal(typeof job.created_at, "number");
      assert.ok(job.updated_at >= job.created_at);
      const expected = response.body.json;
      assert.deepEqual({ ...job, id: expected.id, created_at: expected.created_at, updated_at: expected.updated_at }, expected);
      return job;
    }

    async function prepare(path, expected, terminal = "ready") {
      const [code, row] = await json(path, "POST");
      assert.equal(code, 200);
      assert.ok(["downloading", "ready"].includes(row.status), JSON.stringify(row));
      for (let i = 0; i < 480; i++) {
        const [, state] = await json(path);
        if (state.status === terminal) {
          if (expected) assert.deepEqual(state, expected);
          return;
        }
        assert.equal(state.status, "downloading", JSON.stringify(state));
        await sleep(250);
      }
      throw new Error("The downloaded model did not become ready.");
    }

    async function updates(path) {
      const [status, sse] = await browser.evaluate(`(async () => {
        const response = await call(${JSON.stringify(`${path}/events`)});
        return [response.status, await response.text()];
      })()`);
      assert.equal(status, 200, sse);
      const rows = [...sse.matchAll(/^data: (.*)$/gm)].map(match => JSON.parse(match[1]));
      assert.ok(rows.length, sse);
      const row = rows.at(-1);
      assert.equal(row.phase, "done", JSON.stringify(row));
      assert.equal(row.progress, 100);
      return row;
    }

    if (wanted.includes("piper")) {
      const path = modelRoute(0);
      assert.equal((await json(path))[1].status, "absent");
      const samplePin = manifest.packs["voice-samples"]?.["kristin.wav"];
      if (samplePin) {
        const roster = "/v1/speech/voices?engine=piper-local";
        const kristin = async () => (await json(roster))[1].voices.find(row => row.id === "kristin");
        assert.equal((await kristin()).is_sample_preparable, true);
        assert.equal((await kristin()).is_sample_ready, undefined);
        const sample = await browser.evaluate(`(async () => {
          const response = await call("/v1/speech/voices/kristin/sample?engine=piper-local");
          const audio = await response.arrayBuffer();
          const hash = new Uint8Array(await crypto.subtle.digest("SHA-256", audio));
          return [response.status, response.headers.get("content-type"), audio.byteLength,
            Array.from(hash, b => b.toString(16).padStart(2, "0")).join("")];
        })()`);
        assert.deepEqual(sample, [200, "audio/wav", samplePin.bytes, samplePin.sha256]);
        const ready = await kristin();
        assert.equal(ready.is_sample_ready, true);
        assert.equal(ready.model.status, "absent", "A sample must not install the model.");
      }
      await prepare(path, modelSet[0].response.body.json);
      const short = await browser.evaluate(`(async () => {
        const response = await call("/v1/speech?engine=piper-local", "POST", {text: "This is a local voice."});
        const bytes = await response.arrayBuffer();
        if (response.status !== 200) return [response.status, new TextDecoder().decode(bytes)];
        const audio = new AudioContext({ sampleRate: 22050 });
        try {
          const decoded = await audio.decodeAudioData(bytes);
          return [response.status, response.headers.get("content-type"), decoded.sampleRate, decoded.length,
            decoded.getChannelData(0).some(value => Math.abs(value) > 0.001)];
        } finally { await audio.close(); }
      })()`);
      assert.deepEqual(short.slice(0, 3), [200, "audio/wav", 22050], JSON.stringify(short));
      assert.ok(short[3] > 1024 && short[4]);
      const job = await mediaJob(1);
      const scoped = await mediaJob(3);
      await json(`/v1/speech/jobs/${scoped.id}`, "DELETE");
      const pathJob = `/v1/speech/jobs/${job.id}`;
      const row = await updates(pathJob);
      assert.equal(row.audio.media_type, "audio/wav");
      assert.equal(row.audio.sample_rate, 22050);
      assert.equal(await browser.evaluate(`call(${JSON.stringify(`${pathJob}/audio`)}).then(r => r.arrayBuffer()).then(b => b.byteLength)`), row.audio.bytes);
      assert.equal((await json(`/v1/voice/jobs/${job.id}`))[0], 404);
      assert.equal((await json(pathJob, "DELETE"))[1].is_forgotten, true);
      assert.equal((await json(pathJob))[0], 404);
      console.log(`${browser.version}: Piper ${short[3]} PCM samples; inline WAV, async WAV, SSE and delete`);
    }

    if (wanted.includes("pocket")) {
      const modelPath = "/v1/speech/model?engine=pocket-tts-local&voice_id=alba";
      assert.equal((await json(modelPath))[1].status, "absent");
      await prepare(modelPath);
      const synthesize = voice => browser.evaluate(`(async () => {
        const response = await call("/v1/speech?engine=pocket-tts-local", "POST", { text: "A local voice.", voice: ${JSON.stringify(voice)}, seed: 42 });
        if (response.status !== 200) return [response.status, await response.text()];
        const wav = await response.arrayBuffer();
        const { readWav } = await import("/wave.js");
        const { rate, data } = readWav(new Uint8Array(wav));
        return [rate, data.length, data.some(value => Math.abs(value) > 0.001)];
      })()`);
      const samples = await synthesize("alba");
      assert.equal(samples[0], 24000, JSON.stringify(samples));
      assert.ok(samples[1] > 1024 && samples[2]);
      console.log(`${browser.version}: Pocket ${samples[1]} PCM samples; inline WAV`);
      const voices = "/v1/speech/voices";
      const engine = "engine=pocket-tts-local";
      const qwen = "engine=qwen3-tts-local";
      const id = "browser-clip";
      const voicePath = `${voices}/${id}?${engine}`;
      const samplePath = `${voices}/${id}/sample?${engine}`;
      const clip = wav ? `await fetch("/fixture.wav").then(r => r.arrayBuffer())`
        : `Uint8Array.from(atob(${JSON.stringify((await golden("cover-speech-voices")).exchanges[1].request.body_base64)}), c => c.charCodeAt(0))`;
      const upload = await browser.evaluate(`(async () => reply("${voices}?${qwen}&name=Browser%20Clip&lang=en", "POST", ${clip}, "audio/wav"))()`);
      const row = { id, label: "Browser Clip", language: "en", is_imported: true };
      assert.deepEqual(upload, [201, { voice: row }]);
      row.label = "Saved Clip";
      assert.deepEqual(await json(voicePath, "PATCH", { name: row.label }), [200, { voice: row }]);
      await reopen();
      for (const selector of [engine, qwen]) {
        const [, roster] = await json(`${voices}?${selector}`);
        assert.deepEqual(roster.voices.find(voice => voice.id === id), { ...row, is_sample_ready: true });
      }
      const reference = await browser.evaluate(`(async () => {
        const r = await call("${samplePath}");
        if (r.status !== 200) return [r.status, await r.text()];
        const { readWav } = await import("/wave.js");
        const { rate, data } = readWav(new Uint8Array(await r.arrayBuffer()));
        return [r.status, r.headers.get("content-type"), rate, data.length];
      })()`);
      assert.deepEqual(reference.slice(0, 3), [200, "audio/wav", wav ? 24000 : 8000]);
      assert.ok(reference[3] >= reference[2]);
      await prepare(`/v1/speech/model?${engine}&voice_id=${id}`);
      const custom = await synthesize(id);
      assert.equal(custom[0], 24000, JSON.stringify(custom));
      assert.ok(custom[1] > 1024 && custom[2]);
      assert.deepEqual(await json(voicePath, "DELETE"), [200, { is_forgotten: true }]);
      const [missing, body] = await json(samplePath);
      assert.equal(missing, 404);
      assert.equal(body.error.type, "sample-not-found");
      console.log(`${browser.version}: shared reference clip import, edit, restart, sample, Pocket synthesis and delete`);
    }

    if (wanted.includes("vibevoice")) {
      const path = "/v1/speech/model?engine=vibevoice-local&voice_id=carter";
      assert.equal((await json(path))[1].status, "absent");
      await prepare(path);
      await browser.evaluate(`(() => {
        void (async () => {
          const response = await call("/v1/speech?engine=vibevoice-local", "POST", { text: "A local voice.", voice: "carter", seed: 7 });
          if (response.status !== 200) return [response.status, await response.text()];
          const { readWav } = await import("/wave.js");
          const { rate, data } = readWav(new Uint8Array(await response.arrayBuffer()));
          return [rate, data.length, data.some(value => Math.abs(value) > 0.001)];
        })().then(out => { globalThis.vibevoiceResult = out; }, error => { globalThis.vibevoiceResult = [String(error)]; });
      })()`);
      let out;
      for (let i = 0; i < 760 && !out; i++) {
        out = await browser.evaluate("globalThis.vibevoiceResult ?? null");
        if (!out) await sleep(250);
      }
      assert.equal(out?.[0], 24000, JSON.stringify(out));
      assert.deepEqual(out, [24000, 28800, true]);
      console.log(`${browser.version}: VibeVoice ${out[1]} PCM samples; inline WAV`);
    }

    if (wanted.includes("parakeet")) {
      await prepare(modelRoute(1), modelSet[1].response.body.json);
      for (const index of [2, 4]) {
        const native = await mediaJob(index);
        await json(`/v1/voice/jobs/${native.id}`, "DELETE");
      }
      const [status, job] = await browser.evaluate(`fetch("/fixture.wav").then(r => r.arrayBuffer()).then(wav =>
        reply("/v1/voice?engine=parakeet-local", "POST", wav, "audio/wav"))`);
      assert.equal(status, 202);
      assert.equal(job.direction, "transcribe");
      const row = await updates(`/v1/voice/jobs/${job.id}`);
      assert.equal(row.text, "Ask not what your country can do for you, ask what you can do for your country.");
      assert.ok(row.segments.length > 0 && row.segments.every(segment => segment.end >= segment.start));
      console.log(`${browser.version}: Parakeet ${JSON.stringify(row.text)}`);
    }
    if (wanted.includes("piper")) {
      const piperFiles = manifest.packs[models.piper];
      const pin = Object.entries(piperFiles).find(([name]) => name.endsWith(".onnx.json"))[1];
      const config = `/inference/models/${pin.sha256}`;
      const network = () => [...requests.entries()].filter(([path]) => path.startsWith("/inference/models/"))
        .reduce((count, [, n]) => count + n, 0);
      const previous = network();
      await reopen();
      await prepare(modelRoute(0), modelSet[0].response.body.json);
      assert.equal(network(), previous, "A new Worker must reuse all verified Piper model files.");
      await browser.evaluate(`(async () => {
        const worker = new Worker("/fixture-damage.js");
        try {
          const result = await new Promise((resolve, reject) => {
            worker.onmessage = ({ data }) => resolve(data);
            worker.onerror = () => reject(new Error("The fixture worker did not load."));
            worker.postMessage(${JSON.stringify(pin.sha256)});
          });
          if (result !== "done") throw new Error(result);
        } finally { worker.terminate(); }
      })()`);
      const fetches = requests.get(config);
      await reopen();
      const damaged = await readFile(new URL(`../target/web-full${config}`, import.meta.url));
      damaged[0] ^= 1;
      badFile = { path: config, bytes: damaged };
      await prepare(modelRoute(0), undefined, "failed");
      assert.equal(requests.get(config), fetches + 1);
      badFile = undefined;
      await prepare(modelRoute(0), modelSet[0].response.body.json);
      assert.equal(requests.get(config), fetches + 2);
      assert.equal(network(), previous + 2, "Only the corrupt model file must be fetched again.");
      console.log(`${browser.version}: OPFS reuse; rejected one corrupt download and recovered with the pinned file`);
    }
    assert.equal(requests.has("/fixture-provider"), false);
    if (["piper", "parakeet", "pocket"].every(model => wanted.includes(model))) console.log(`${browser.version}: 6 native bodies matched (4 job receipts, 2 ready rows)`);
    console.log(`${browser.version}: authenticated full boot, lazy inference and cold live refusal`);
  } finally {
    await browser?.close();
    await new Promise(resolve => server.close(resolve));
    await rm(home, { recursive: true, force: true, maxRetries: 5 });
  }
}
