import { readFile } from "node:fs/promises";
import { resolve, sep } from "node:path";
import { pathToFileURL } from "node:url";
import { brotliCompressSync, constants, gzipSync } from "node:zlib";

const full = process.argv.includes("--full");
const base = process.env.VIS_WEB_PACKAGE_OUT ? pathToFileURL(resolve(process.env.VIS_WEB_PACKAGE_OUT) + sep)
  : new URL(full ? "../target/web-full/" : "../target/web/", import.meta.url);
const { boot, routes } = await import(new URL("pkg/boot-assets.js", base));

const files = [`pkg/${boot}`, "pkg/boot-assets.js", "pkg/vis_wasm.js", "boot.js", "index.html", "demo.js",
  "page.js", "page-fetch.js", "router.js", "route.js", "worker.js", "worker-host.js", "config.js", "transport.js", "storage.js"];
if (full) files.push("inference-host.js");
const lazy = ["storage-worker.js", "pkg/browser_storage.js", "pkg/browser_storage_bg.wasm",
  "sqlite/index.mjs", "sqlite/sqlite3.wasm", "pkg/browser_yaml.js", "pkg/browser_yaml_bg.wasm"];
const turns = [`pkg/${routes}`, "turns/vis_wasm.js", "turns/vis_wasm_bg.wasm", "turn-worker.js", "runtime-socket.js",
  "local-runtime.js", "runtime-package.js", "provider-fetch.js", "chat.js", "credentials.js", "page-update.js"];
const totals = [0, 0, 0];
console.log("browser sizes (bytes): file raw gzip brotli");
for (const file of [...files, ...(process.argv.includes("--storage") ? lazy : []), ...(process.argv.includes("--turns") ? turns : [])]) {
  const bytes = await readFile(new URL(file, base));
  const gzip = gzipSync(bytes, { level: 9 }).length;
  const brotli = brotliCompressSync(bytes, {
    params: { [constants.BROTLI_PARAM_QUALITY]: 11 },
  }).length;
  if (files.includes(file)) [bytes.length, gzip, brotli].forEach((size, i) => { totals[i] += size; });
  console.log(file, bytes.length, gzip, brotli);
}
// Only the full edition has a boot budget. vis-micro is reported, not limited.
const budget = await readFile(new URL("../SIZES", import.meta.url), "utf8");
const limit = full ? Number(/^web_full_boot_gzip (\d+)$/m.exec(budget)[1]) : Infinity;
const openapi = await readFile(new URL("openapi.json.gz", base));
console.log("lazy OpenAPI asset (raw, gzip, brotli):", openapi.length, gzipSync(openapi, { level: 9 }).length,
  brotliCompressSync(openapi, { params: { [constants.BROTLI_PARAM_QUALITY]: 11 } }).length);
console.log(`browser boot total (raw, gzip, brotli): ${totals.join(" ")}${full ? ` (gzip limit: ${limit})` : ""}`);
if (totals[1] > limit) process.exitCode = 1;

if (full && process.argv.includes("--inference")) {
  const lock = JSON.parse(await readFile(new URL("onnxruntime.lock.json", import.meta.url)));
  const manifest = JSON.parse(await readFile(new URL("inference/manifest.json", base)));
  const names = ["inference-page.js", "speech-catalog.js", "inference/catalog.js", "voice-host.js",
    "decision-body.js", "inference/gliner-pin.js", "inference-worker.js", "decision-registry.js", "gliner.js", "voice-page.js", "voice-worklet.js", "voice-clips.js", "model-store.js", "ort.js", "laya.js",
    "inference/decisions/browser_decisions.js", "inference/decisions/browser_decisions_bg.wasm", "piper.js", "pocket.js", "parakeet.js", "parakeet-fbank.js", "vibevoice.js", "wave.js",
    "inference/manifest.json", "inference/ort/LICENSE", ...Object.keys(lock.files).map(name => `inference/ort/${name}`),
    ...Object.keys(manifest.espeak).map(name => `inference/espeak/${name}`)];
  for (const name of names) {
    const bytes = await readFile(new URL(name, base));
    console.log("lazy", name, bytes.length, gzipSync(bytes, { level: 9 }).length);
  }
  for (const [id, files] of Object.entries(manifest.packs)) {
    console.log("model", id, Object.values(files).reduce((sum, pin) => sum + pin.bytes, 0), "raw bytes");
  }
}
