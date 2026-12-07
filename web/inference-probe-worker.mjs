// This worker measures graph support only. It is not a gateway service.
const ints = (ort, values, shape) => new ort.Tensor("int64", BigInt64Array.from(values, BigInt), shape);

async function laya(session, ort, decision) {
  const row = decision ? JSON.parse(decision.row()) : {
    input_ids: [0, 123, 456, 789, 101, 102, 103, 1], marker_pos: [2, 4], qtype: [0],
  };
  const width = row.input_ids.length;
  const markers = row.marker_pos.length;
  const attention = Array(width).fill(1);
  if (!decision) attention[width - 1] = 0;
  const result = await session.run({
    input_ids: ints(ort, row.input_ids, [1, width]),
    attention_mask: ints(ort, attention, [1, width]),
    marker_pos: ints(ort, row.marker_pos, [1, markers]),
    marker_mask: new ort.Tensor("bool", new Uint8Array(markers).fill(1), [1, markers]),
    qtype: ints(ort, row.qtype, [1]),
  });
  const outputs = Object.fromEntries(Object.entries(result).map(([key, value]) => [key, [...value.data]]));
  if (outputs.logits?.length !== 2 || outputs.act_logits?.length !== 2
      || !Object.values(outputs).flat().every(Number.isFinite)) throw new Error("Unexpected graph output.");
  if (!decision) return { outputs };
  return { reply: JSON.parse(decision.finish(result.logits.data, result.act_logits.data)) };
}

async function piper(session, ort) {
  // Kristin phonemes for "hello.", with beginning, padding and end tokens.
  const ids = [1, 0, 20, 0, 59, 0, 24, 0, 27, 0, 100, 0, 10, 0, 2];
  const result = await session.run({
    input: ints(ort, ids, [1, ids.length]),
    input_lengths: ints(ort, [ids.length], [1]),
    scales: new ort.Tensor("float32", Float32Array.of(0.667, 1, 0.8), [3]),
  });
  return piperWav(result.output?.data);
}

function piperWav(samples) {
  if (!samples?.length || samples.length > 220500 || !samples.every(Number.isFinite)
      || !samples.some(sample => Math.abs(sample) > 0.001)) throw new Error("Unexpected Piper waveform.");
  return { samples: samples.length, sampleRate: 22050, wav: pcmWav(samples, 22050) };
}

function pcmWav(samples, sampleRate) {
  const data = new ArrayBuffer(44 + samples.length * 2);
  const view = new DataView(data);
  const ascii = (at, text) => [...text].forEach((ch, index) => view.setUint8(at + index, ch.charCodeAt(0)));
  ascii(0, "RIFF");
  view.setUint32(4, data.byteLength - 8, true);
  ascii(8, "WAVEfmt ");
  view.setUint32(16, 16, true);
  view.setUint16(20, 1, true); // PCM
  view.setUint16(22, 1, true); // mono
  view.setUint32(24, sampleRate, true);
  view.setUint32(28, 2 * sampleRate, true);
  view.setUint16(32, 2, true);
  view.setUint16(34, 16, true);
  ascii(36, "data");
  view.setUint32(40, 2 * samples.length, true);
  samples.forEach((value, index) => view.setInt16(44 + 2 * index,
    Math.round(32767 * Math.max(-1, Math.min(1, value))), true));
  return data;
}

async function readVerified(directory, name, pin) {
  const valid = async bytes => bytes.byteLength === pin.bytes &&
    new Uint8Array(await crypto.subtle.digest("SHA-256", bytes))
      .reduce((hex, byte) => hex + byte.toString(16).padStart(2, "0"), "") === pin.sha256;
  const entry = await directory.getFileHandle(pin.sha256, { create: true });
  const cached = await entry.getFile();
  if (cached.size === pin.bytes) {
    const bytes = await cached.arrayBuffer();
    if (await valid(bytes)) return new Uint8Array(bytes);
  }
  const response = await fetch(`/model/${name}`, { cache: "no-store" });
  if (!response.ok || +response.headers.get("Content-Length") !== pin.bytes) {
    throw new Error("Unexpected model response.");
  }
  const bytes = await response.arrayBuffer();
  if (!(await valid(bytes))) throw new Error("Model file does not match the archive.");
  const access = await entry.createSyncAccessHandle();
  try {
    const data = new Uint8Array(bytes);
    for (let at = 0; at < data.length;) {
      const wrote = access.write(data.subarray(at), { at });
      if (wrote <= 0) throw new Error("Could not store verified model bytes.");
      at += wrote;
    }
    access.truncate(bytes.byteLength);
    access.flush();
    return data;
  } finally { access.close(); }
}

self.onmessage = async ({ data: { provider, fixture, graph, pins, damage, revision, optimization } }) => {
  const start = performance.now();
  let phase = "runtime";
  try {
    const tract = provider === "tract";
    const gpu = provider === "webgpu";
    if (gpu && !(await navigator.gpu?.requestAdapter())) throw new Error("No WebGPU adapter.");
    const name = tract ? "vis_tract_probe.mjs" : gpu ? "ort.webgpu.min.mjs" : "ort.wasm.min.mjs";
    const engine = await import(`/engine/${name}`);
    if (tract) await engine.default();
    else {
      engine.env.wasm.numThreads = 1;
      engine.env.wasm.wasmPaths = new URL("/engine/", self.location.href).href;
    }
    phase = "storage";
    const directory = Object.keys(pins).length ? await (await navigator.storage.getDirectory())
      .getDirectoryHandle("inference-probe", { create: true }) : null;
    if (damage) {
      const entry = await directory.getFileHandle(pins[graph].sha256);
      const access = await entry.createSyncAccessHandle();
      try {
        const byte = new Uint8Array(1);
        if (access.read(byte, { at: 0 }) !== 1) throw new Error("Expected a cached model.");
        byte[0] ^= 0xff;
        if (access.write(byte, { at: 0 }) !== 1) throw new Error("Could not change the test byte.");
        access.flush();
      } finally { access.close(); }
    }
    const model = name => directory ? readVerified(directory, name, pins[name])
      : new URL(`/model/${name}`, self.location.href).href;
    const graphData = await model(graph);
    const sidecar = fixture === "laya" ? await model("model.onnx.data") : null;
    let decision;
    if (revision) {
      phase = "tokenizer";
      const bindings = await import("/laya/browser_laya.mjs");
      await bindings.default();
      const bytes = async path => {
        const source = await model(path);
        if (typeof source !== "string") return source;
        const response = await fetch(source);
        if (!response.ok) throw new Error("Laya fixture file is not available.");
        return new Uint8Array(await response.arrayBuffer());
      };
      const [config, tokenizer] = await Promise.all([bytes("rl_agent_config.json"), bytes("tokenizer/tokenizer.json")]);
      decision = new bindings.LayaFixture(config, tokenizer, revision);
    }
    if (tract) {
      const modelBytes = typeof graphData === "string" ? new Uint8Array(await (await fetch(graphData)).arrayBuffer()) : graphData;
      phase = "run";
      const at = performance.now();
      const output = piperWav(engine.piper(modelBytes));
      const runMs = performance.now() - at;
      const rtf = runMs * output.sampleRate / (1000 * output.samples);
      self.postMessage({ provider, loadMs: at - start, runMs, rtf, ...output }, [output.wav]);
      return;
    }
    phase = "session";
    const session = await engine.InferenceSession.create(graphData, {
      executionProviders: [provider],
      ...(optimization ? { graphOptimizationLevel: optimization } : {}),
      ...(fixture === "laya" ? {
        externalData: [{ path: "model.onnx.data", data: sidecar }],
      } : {}),
    });
    const loadMs = performance.now() - start;
    let output, runMs;
    try {
      phase = "run";
      const at = performance.now();
      output = await (fixture === "laya" ? laya : piper)(session, engine, decision);
      runMs = performance.now() - at;
      if (output.sampleRate) output.rtf = runMs * output.sampleRate / (1000 * output.samples);
    } finally {
      decision?.free();
      await session.release();
    }
    self.postMessage({ provider, loadMs, runMs, ...output }, output.wav ? [output.wav] : []);
  } catch (error) {
    self.postMessage({ provider, phase, message: error.message ?? String(error) });
  }
};
