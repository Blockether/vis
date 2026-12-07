// Run pinned graphs in a dedicated Worker. Use fixture assets only.
import { execFile } from "node:child_process";
import { createHash } from "node:crypto";
import { createReadStream } from "node:fs";
import { mkdtemp, readFile, rm, stat } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { once } from "node:events";
import { isDeepStrictEqual, promisify } from "node:util";
import { openBrowser } from "./chromium.mjs";

const [engineDir, archive, provider = "wasm", fixture = "laya", cache] = process.argv.slice(2);
const tract = provider === "tract";
if (!engineDir || !archive || !["wasm", "webgpu", "tract"].includes(provider) || !["laya", "piper"].includes(fixture) || (tract && fixture !== "piper") || (cache && cache !== "opfs")) {
  console.error("Usage: node web/inference-probe.mjs ENGINE_DIR MODEL_ARCHIVE [wasm|webgpu|tract] [laya|piper] [opfs]");
  process.exit(2);
}
const lock = JSON.parse(await readFile(new URL("./onnxruntime.lock.json", import.meta.url)));
const gpu = provider === "webgpu";
const files = (tract ? ["vis_tract_probe.mjs", "vis_tract_probe_bg.wasm"]
  : gpu ? ["ort.webgpu.min.mjs", "ort-wasm-simd-threaded.asyncify.mjs", "ort-wasm-simd-threaded.asyncify.wasm"]
  : ["ort.wasm.min.mjs", "ort-wasm-simd-threaded.mjs", "ort-wasm-simd-threaded.wasm"]);
const assets = new Map();
for (const name of files) {
  const path = join(engineDir, name);
  if (!tract) {
    const bytes = await readFile(path);
    const expected = lock.files[name];
    if (bytes.length !== expected.bytes || createHash("sha256").update(bytes).digest("hex") !== expected.sha256) {
      throw new Error(`Unexpected ONNX Runtime asset: ${name}`);
    }
  }
  assets.set(`/engine/${name}`, path);
}
const laya = fixture === "laya";
const catalog = laya ? "decisions" : "speech";
const manifest = JSON.parse(await readFile(new URL(
  `../crates/inference/vis-inference-catalog/${catalog}-manifest.json`, import.meta.url,
)));
const id = laya ? "laya-typed-decisions" : "piper-en_US-kristin-medium";
const entry = manifest.find(entry => entry.id === id);
const model = laya ? entry.artifacts["inference-int8"] : entry.sources[0];
const digest = createHash("sha256");
let archiveBytes = 0;
for await (const chunk of createReadStream(archive)) {
  archiveBytes += chunk.length;
  if (archiveBytes > model.bytes) throw new Error("Unexpected model archive size.");
  digest.update(chunk);
}
if (archiveBytes !== model.bytes || digest.digest("hex") !== model.sha256) {
  throw new Error("Model archive does not match the native catalog.");
}
const layaBindings = laya && process.env.VIS_BROWSER_LAYA_PROBE;
const expectedDecision = layaBindings ? JSON.parse(await readFile(new URL(
  "../tests/golden/cover-decision-local.json", import.meta.url,
))).exchanges[0].response.body.json : null;
const optimization = process.env.VIS_PROBE_ORT_OPT;
if (optimization && !["disabled", "basic", "extended", "all"].includes(optimization)) {
  throw new Error("Invalid ORT graph optimization level.");
}
if (layaBindings) {
  for (const name of ["browser_laya.mjs", "browser_laya_bg.wasm"]) {
    assets.set(`/laya/${name}`, join(layaBindings, name));
  }
}
const graphFiles = laya ? ["model.onnx", "model.onnx.data"] : entry.requires.slice(0, 1);
if (layaBindings) graphFiles.push("rl_agent_config.json", "tokenizer/tokenizer.json");
const members = laya ? graphFiles : graphFiles.map(name => `${entry["install-dir"]}/${name}`);
const script = await readFile(new URL("./inference-probe-worker.mjs", import.meta.url));
const downloads = new Map();
const server = createServer(async (req, res) => {
  const path = req.url;
  if (req.method !== "GET") return res.writeHead(405).end();
  if (path === "/") return res.writeHead(200, { "Content-Type": "text/html" }).end("<!doctype html>");
  if (path === "/worker.js") return res.writeHead(200, { "Content-Type": "text/javascript" }).end(script);
  const file = assets.get(path);
  if (!file) return res.writeHead(404).end();
  if (path.startsWith("/model/")) downloads.set(path, (downloads.get(path) ?? 0) + 1);
  try {
    const { size } = await stat(file);
    const type = file.endsWith(".mjs") ? "text/javascript" : file.endsWith(".wasm") ? "application/wasm" : "application/octet-stream";
    res.writeHead(200, { "Content-Type": type, "Content-Length": size, "Cache-Control": "no-store" });
    createReadStream(file).on("error", error => res.destroy(error)).pipe(res);
  } catch { res.writeHead(404).end(); }
});
const home = await mkdtemp(join(tmpdir(), "vis-ort-probe-"));
let browser;
try {
  const extract = promisify(execFile);
  if (laya) await extract("unzip", ["-qq", "-o", resolve(archive), ...members, "-d", home]);
  else await extract("tar", ["-xjf", resolve(archive), "-C", home, ...members]);
  for (const [index, name] of graphFiles.entries()) assets.set(`/model/${name}`, join(home, members[index]));
  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  browser = await openBrowser(home, `http://127.0.0.1:${server.address().port}/`);
  const pins = {};
  if (cache) {
    // These file pins come only from the verified archive above.
    for (const [index, name] of graphFiles.entries()) {
      const file = join(home, members[index]);
      const digest = createHash("sha256");
      for await (const chunk of createReadStream(file)) digest.update(chunk);
      pins[name] = { bytes: (await stat(file)).size, sha256: digest.digest("hex") };
    }
  }
  const run = (damage = false) => browser.evaluate(`new Promise((resolve, reject) => {
    const worker = new Worker('/worker.js', {type: 'module'});
    worker.onmessage = async ({ data }) => {
      worker.terminate();
      try {
        const { wav, ...result } = data;
        if (wav) {
          const audio = new OfflineAudioContext(1, 1, result.sampleRate);
          const decoded = await audio.decodeAudioData(wav);
          if (decoded.length !== result.samples || decoded.numberOfChannels !== 1) {
            throw new Error('The browser did not decode the expected PCM WAV.');
          }
          result.wav = true;
        }
        resolve(result);
      } catch (error) { reject(error); }
    };
    worker.onerror = event => { worker.terminate(); reject(new Error(event.message)); };
    worker.postMessage(${JSON.stringify({ provider, fixture, graph: graphFiles[0], pins, damage, optimization, revision: layaBindings ? entry.revision : null })});
  })`);
  const cold = await run();
  console.log(JSON.stringify({ browser: browser.version, fixture, ...cold }));
  if (cold.message) process.exitCode = 1;
  else if (expectedDecision && !isDeepStrictEqual(cold.reply, expectedDecision)) {
    console.error(`Laya decision differs from the golden reply: ${JSON.stringify(expectedDecision)}`);
    process.exitCode = 1;
  } else if (cache) {
    const warm = await run();
    const damaged = await run(true);
    if (warm.message || damaged.message) throw new Error(warm.message ?? damaged.message);
    if (expectedDecision && (!isDeepStrictEqual(warm.reply, expectedDecision)
      || !isDeepStrictEqual(damaged.reply, expectedDecision))) throw new Error("The cached Laya reply differs.");
    if (graphFiles.some((name, index) => downloads.get(`/model/${name}`) !== (index === 0 ? 2 : 1))) {
      throw new Error("OPFS did not reuse verified bytes or replace a damaged entry.");
    }
    console.log(JSON.stringify({ cache, warmLoadMs: warm.loadMs, repairedLoadMs: damaged.loadMs,
      downloads: Object.fromEntries(downloads) }));
  }
} finally {
  await browser?.close();
  server.closeAllConnections();
  server.close();
  await rm(home, { recursive: true, force: true });
}
