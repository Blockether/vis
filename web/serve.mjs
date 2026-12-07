import { createReadStream } from "node:fs";
import { pipeline } from "node:stream/promises";
import { readFile, stat } from "node:fs/promises";
import { createServer } from "node:http";
import { fileURLToPath, pathToFileURL } from "node:url";

// A diagnostic package, such as a heap census build, can replace either directory.
const directory = (name, fallback) => process.env[name]
  ? pathToFileURL(process.env[name].replace(/\/?$/, "/")) : new URL(fallback, import.meta.url);
const micro = directory("VIS_WEB_DIR", "../target/web/");
const full = directory("VIS_WEB_FULL_DIR", "../target/web-full/");
const media = new Map([
  ["html", "text/html; charset=utf-8"], ["js", "text/javascript"], ["wasm", "application/wasm"],
  ["mjs", "text/javascript"], ["gz", "application/gzip"], ["json", "application/json"],
  ["txt", "text/plain"], ["tiktoken", "application/octet-stream"],
]);
const files = new Set(["index.html", "demo.js", "page.js", "page-update.js", "worker.js", "transport.js", "config.js", "router.js", "route.js",
  "boot.js", "pkg/vis_wasm.js", "pkg/boot-assets.js", "storage.js", "storage-worker.js",
  "pkg/browser_storage.js", "pkg/browser_storage_bg.wasm",
  "pkg/browser_yaml.js", "pkg/browser_yaml_bg.wasm", "turns/vis_wasm.js", "turns/vis_wasm_bg.wasm",
  "worker-host.js", "turn-worker.js", "runtime-socket.js", "local-runtime.js", "runtime-package.js", "chat.js", "credentials.js",
  "sqlite/index.mjs", "sqlite/sqlite3.wasm", "provider-fetch.js", "page-fetch.js", "openapi.json.gz",
  "tokenizer/o200k_base.tiktoken", "tokenizer/categories.txt"]);

const inferenceFiles = new Set(["inference-worker.js", "inference-host.js", "inference-page.js", "speech-catalog.js",
  "voice-host.js", "voice-page.js", "voice-worklet.js", "voice-clips.js", "decision-body.js",
  "decision-registry.js", "gliner.js", "inference/gliner-pin.js",
  "vibevoice.js", "laya.js", "inference/decisions/browser_decisions.js", "inference/decisions/browser_decisions_bg.wasm",
  "model-store.js", "piper.js", "pocket.js", "parakeet.js", "parakeet-fbank.js", "ort.js", "wave.js",
  "inference/manifest.json", "inference/catalog.js", "inference/espeak/espeak-ng.js",
  "inference/espeak/espeak-ng.wasm", "inference/espeak/LICENSE", "inference/ort/LICENSE"]);
const manualFile = /^vis-docs\/(?:[A-Za-z0-9_-][A-Za-z0-9._-]*\/)*[A-Za-z0-9_-][A-Za-z0-9._-]*$/;
const modelFile = /^inference\/models\/[0-9a-f]{64}$/;
const ortFile = /^inference\/ort\/ort(?:\.(?:wasm|webgpu)\.min\.mjs|-wasm-simd-threaded(?:\.asyncify)?\.(?:mjs|wasm))$/;

async function serve(req, res, base, isFull = base === full) {
  const target = req.url?.split("?", 1)[0];
  const name = target === "/" ? "index.html" : target?.slice(1);
  if (!(req.method === "GET" || req.method === "HEAD") || !(files.has(name) || manualFile.test(name)
      || /^pkg\/(?:boot|routes)-[0-9a-f]{64}\.wasm$/.test(name)
      || (isFull && (inferenceFiles.has(name) || modelFile.test(name) || ortFile.test(name))))) {
    res.writeHead(404, { "Content-Type": "text/plain" }).end("Not found\n");
    return;
  }
  try {
    const url = new URL(name, base);
    if (modelFile.test(name)) {
      const { size } = await stat(url);
      res.writeHead(200, { "Content-Type": "application/octet-stream", "Content-Length": size,
        "Cache-Control": "public, max-age=31536000, immutable", "X-Content-Type-Options": "nosniff" });
      if (req.method === "HEAD") res.end();
      else await pipeline(createReadStream(url), res);
      return;
    }
    const bytes = await readFile(url);
    res.writeHead(200, {
      "Content-Type": media.get(name.split(".").pop()) ?? "text/plain",
      "Content-Length": bytes.length,
      "Cache-Control": "no-store",
      "X-Content-Type-Options": "nosniff",
    });
    res.end(req.method === "HEAD" ? undefined : bytes);
  } catch (error) {
    if (!res.headersSent) res.writeHead(error.code === "ENOENT" ? 404 : 500).end();
  }
}

export const serveDemo = (req, res, base = micro) => serve(req, res, base, false);
export const serveFull = (req, res, base = full) => serve(req, res, base, true);
// WebSocket handshakes reach the origin server, not the Service Worker.
export function refuseVoiceSocket(server) {
  server.on("upgrade", (req, socket) => {
    if (!/^\/v1\/sessions\/[^/]+\/voice\/live\/[^/]+\/media(?:\?|$)/.test(req.url)) {
      socket.destroy();
      return;
    }
    const body = JSON.stringify({ error: { type: "voice-media-unavailable",
      message: "This browser gateway has no WebSocket voice relay. Use the gateway page's MessagePort." } });
    socket.end(`HTTP/1.1 501 Not Implemented\r\nConnection: close\r\nContent-Type: application/json\r\nCache-Control: no-store\r\nContent-Length: ${Buffer.byteLength(body)}\r\n\r\n${body}`);
  });
}
export function demoServer(isFull = false, base = isFull ? full : micro) {
  const server = createServer((req, res) => serve(req, res, base, isFull));
  if (isFull) refuseVoiceSocket(server);
  return server;
}

export function listen(server, port) {
  return new Promise((resolve, reject) => {
    server.once("error", reject);
    server.listen(port, "127.0.0.1", () => {
      server.removeListener("error", reject);
      resolve(server.address().port);
    });
  });
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const args = process.argv.slice(2);
  const isFull = args[0] === "--full";
  if (isFull) args.shift();
  const port = await listen(demoServer(isFull), Number(args[0] ?? "8096"));
  console.log(`Vis browser demo: http://127.0.0.1:${port}/`);
}
