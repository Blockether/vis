let sessionRuntime;

async function load(kind) {
  const gpu = kind === "webgpu";
  const engine = await (gpu ? import("./inference/ort/ort.webgpu.min.mjs") : import("./inference/ort/ort.wasm.min.mjs"));
  engine.env.wasm.numThreads = 1;
  engine.env.wasm.wasmPaths = new URL("./inference/ort/", import.meta.url).href;
  return engine;
}

export async function session(graph) {
  if (!sessionRuntime) {
    sessionRuntime = (async () => {
      try {
        if (await navigator.gpu?.requestAdapter()) return { engine: await load("webgpu"), provider: "webgpu" };
      } catch { /* CPU execution remains available. */ }
      return { engine: await load("wasm"), provider: "wasm" };
    })().catch(error => { sessionRuntime = undefined; throw error; });
  }
  const runtime = await sessionRuntime;
  // Use the Wasm provider of the same bundle if a graph cannot start on GPU.
  const create = provider => runtime.engine.InferenceSession.create(graph, { executionProviders: [provider] });
  try {
    return { ort: runtime.engine, graph: await create(runtime.provider) };
  } catch (error) {
    if (runtime.provider !== "webgpu") throw error;
    return { ort: runtime.engine, graph: await create("wasm") };
  }
}

// Decisions use the Wasm execution provider to keep one recorded result.
let cpuRuntime;
export async function cpuSession(bytes, options) {
  cpuRuntime ??= load("wasm").catch(error => { cpuRuntime = undefined; throw error; });
  const ort = await cpuRuntime;
  const graph = await ort.InferenceSession.create(bytes, { ...options, executionProviders: ["wasm"] });
  return { ort, graph };
}

export const ints = (ort, values, shape) => new ort.Tensor("int64", BigInt64Array.from(values, BigInt), shape);
