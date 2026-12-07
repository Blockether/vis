import catalog from "./inference/catalog.js";
import { piperSample, status, usesVoiceClips, voices } from "./speech-catalog.js";

let worker;
const pending = new Map();
const peers = new Set();
let serial = 0;

function stopWorker() {
  worker?.terminate();
  worker = undefined;
  for (const { port, request } of pending.values()) port.postMessage({ id: request });
  pending.clear();
}

function openWorker() {
  if (worker) return worker;
  worker = new Worker(new URL("./inference-worker.js", import.meta.url), { type: "module" });
  worker.onmessage = ({ data: { id, output } }) => {
    const request = pending.get(id);
    if (!request) return;
    pending.delete(id);
    request.port.postMessage({ id: request.request, output }, output instanceof Uint8Array ? [output.buffer] : []);
  };
  worker.onerror = stopWorker;
  return worker;
}

// A port is private to the tab and the authenticated gateway generation.
export function inferencePort() {
  const { port1, port2 } = new MessageChannel();
  peers.add(port1);
  port1.onmessage = ({ data: { id, op, args, bytes, close } }) => {
    if (close) {
      port1.close();
      peers.delete(port1);
      for (const [key, request] of pending) if (request.port === port1) pending.delete(key);
      return;
    }
    if (!worker) {
      const data = JSON.parse(args);
      const model = () => status(data);
      const pocket = data?.engine === "pocket-tts-local";
      const post = output => port1.postMessage({ id, output });
      if (op === "decision-state") return post(catalog.packs.includes("laya-typed-decisions") ? "1" : "0");
      if (["decision-versions", "decision-resolve", "decision-alias", "decision-gliner-state"].includes(op)) {
        void import("./decision-registry.js").then(m => m.registry(op, data))
          .then(row => post(JSON.stringify(row)), () => post(undefined));
        return;
      }
      if (!pocket && op === "status") return post(JSON.stringify(model()));
      if (!usesVoiceClips(data?.engine) && op === "voices") return post(JSON.stringify(voices(data, status)));
      if (op === "sample-clip" && !usesVoiceClips(data?.engine) && !piperSample(data?.engine, data?.id)) return post(null);
      if (["job", "next", "audio", "forget"].includes(op)) return post(op === "audio" ? null : "null");
      if (!pocket && op === "prepare") {
        const row = model();
        if (row.status !== "absent") return post(JSON.stringify(row));
      }
    }
    if (pending.size >= 128) {
      port1.postMessage({ id });
      return;
    }
    const key = ++serial;
    pending.set(key, { port: port1, request: id });
    try {
      openWorker().postMessage({ id: key, op, args, bytes }, bytes instanceof Uint8Array ? [bytes.buffer] : []);
    } catch {
      pending.delete(key);
      port1.postMessage({ id });
    }
  };
  return port2;
}

addEventListener("pagehide", () => {
  stopWorker();
  for (const port of peers) port.close();
  peers.clear();
});
