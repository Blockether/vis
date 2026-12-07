// Record the largest observed Wasm memory, not browser RSS or GPU memory.
const memories = new Set();
const Memory = WebAssembly.Memory;
WebAssembly.Memory = new Proxy(Memory, {
  construct(target, args, receiver) {
    const memory = Reflect.construct(target, args, receiver);
    memories.add(memory);
    return memory;
  },
});
let peak = 0;
function measure() {
  for (const memory of memories) peak = Math.max(peak, memory.buffer.byteLength);
  return peak;
}

self.onmessage = async ({ data: { graphs, provider } }) => {
  const sessions = [];
  const loaded = [];
  let phase = "adapter";
  try {
    if (provider === "webgpu" && !await navigator.gpu?.requestAdapter()) throw new Error("No WebGPU adapter.");
    const ort = await import(`/inference/ort/ort.${provider}.min.mjs`);
    ort.env.wasm.numThreads = 1;
    ort.env.wasm.wasmPaths = new URL("/inference/ort/", self.location.href).href;
    const sample = setInterval(measure, 25);
    try {
      for (const pin of graphs) {
        phase = `fetch ${pin.path}`;
        const response = await fetch(`/graph/${pin.sha256}`, { redirect: "error" });
        if (!response.ok) throw new Error("The checked graph is not available.");
        const bytes = new Uint8Array(await response.arrayBuffer());
        if (bytes.length !== pin.bytes) throw new Error("Wrong graph size.");
        phase = `create ${pin.path}`;
        const start = performance.now();
        sessions.push(await ort.InferenceSession.create(bytes, { executionProviders: [provider] }));
        loaded.push({ graph: pin.path, ms: Math.round(performance.now() - start), wasmBytes: measure() });
        self.postMessage({ progress: loaded.at(-1) });
      }
    } finally { clearInterval(sample); }
    self.postMessage({ loaded, wasmBytes: measure() });
  } catch (error) {
    self.postMessage({ loaded, wasmBytes: measure(), phase, error: error.message ?? String(error) });
  }
};
