import { installed } from "./model-store.js";
import { cpuSession, ints } from "./ort.js";
import { wav } from "./wave.js";

const width = 64;
const maxPositions = 8192;
const bounded = (n, high) => Number.isSafeInteger(n) && n > 0 && n <= high;
const cacheNames = (layers, prefix) => Array.from({ length: layers }, (_, i) =>
  [`${prefix}_key_${i}`, `${prefix}_value_${i}`]).flat();
const f32 = (ort, data, shape) => new ort.Tensor("float32", data, shape);
const parse = bytes => JSON.parse(new TextDecoder().decode(bytes));

function prompt(ort, bytes, specs) {
  const result = new Map();
  const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  let budget = 128 * 1024 * 1024;
  for (const { name, shape, offset, bytes: size } of specs) {
    if (typeof name !== "string" || name.length > 96 || result.has(name) || !bounded(shape.length, 4)
      || !shape.every(n => bounded(n, 16384)) || size !== 2 * shape.reduce((a, b) => a * b, 1)
      || !Number.isSafeInteger(offset) || offset < 0 || offset + size > bytes.length || size > budget) {
      throw new Error("Invalid VibeVoice speaker tensor.");
    }
    budget -= size;
    const bits = new Uint32Array(size / 2);
    for (let i = 0; i < bits.length; i++) bits[i] = view.getUint16(offset + 2 * i, true) << 16;
    result.set(name, f32(ort, new Float32Array(bits.buffer), shape));
  }
  return result;
}

function noiseSource(seed) {
  const wrap = n => BigInt.asUintN(64, n);
  let state = BigInt(seed);
  const uniform = () => {
    state = wrap(state + 0x9E3779B97F4A7C15n);
    let next = wrap((state ^ (state >> 30n)) * 0xBF58476D1CE4E5B9n);
    next = wrap((next ^ (next >> 27n)) * 0x94D049BB133111EBn);
    return Number((next ^ (next >> 31n)) >> 11n) / 2 ** 53;
  };
  return () => {
    const samples = new Float32Array(width);
    for (let i = 0; i < width; i += 2) {
      const r = Math.sqrt(-2 * Math.log(1 - uniform()));
      const t = 2 * Math.PI * uniform();
      samples[i] = r * Math.cos(t);
      samples[i + 1] = r * Math.sin(t);
    }
    return samples;
  };
}

function steps(graph, layers) {
  const past = cacheNames(layers, "past");
  const present = cacheNames(layers, "present");
  return async (speaker, prefix, previous, inputs, signal) => {
    signal?.throwIfAborted();
    for (const [i, name] of past.entries()) inputs[name] = previous?.[present[i]] ?? speaker.get(`${prefix}.${name}`);
    const next = await graph.run(inputs);
    if (!next.hidden || present.some(name => !next[name])) throw new Error("Invalid VibeVoice language output.");
    return next;
  };
}

export async function loadVibeVoice(files) {
  const read = name => installed(files[name]);
  const config = parse(await read("vibevoice.json"));
  const { sample_rate: rate, base_layers: baseLayers, tts_layers: ttsLayers,
    text_window: textWindow, speech_window: speechWindow } = config;
  if (rate !== 24000 || !bounded(baseLayers, 128) || !bounded(ttsLayers, 128)
    || !bounded(textWindow, 1024) || !bounded(speechWindow, 1024)) throw new Error("Invalid VibeVoice metadata.");
  const index = parse(await read("voices.json"));
  const module = await import("./inference/decisions/browser_decisions.js");
  await module.default();
  const tokenizer = new module.BrowserSpeechTokens(await read("tokenizer.json"));
  const loaded = [];
  try {
    for (const file of ["base_lm.onnx", "tts_lm.onnx", "diffusion.onnx", "acoustic_decoder.onnx"]) {
      loaded.push(await cpuSession(await read(file)));
    }
  } catch (error) {
    for (const { graph } of loaded) await graph.release();
    tokenizer.free();
    throw error;
  }
  const [{ ort, graph: base }, { graph: language }, { graph: diffusion }, { graph: decoder }] = loaded;
  const baseStep = steps(base, baseLayers);
  const speechStep = steps(language, ttsLayers);
  const guidance = f32(ort, Float32Array.of(1.5), [1]);
  let voiceId, voice;
  return async (text, progress, signal, request) => {
    const id = request.voice ?? "carter";
    if (id !== voiceId) {
      const entry = index.voices.find(row => row.id === id);
      if (!entry) throw new Error("No VibeVoice voice has this name.");
      voice = prompt(ort, await read("voices.bin"), entry.tensors);
      voiceId = id;
    }
    const tokens = tokenizer.encode(text);
    if (!bounded(tokens.length, maxPositions)) throw new Error("Invalid VibeVoice text token count.");
    const noise = noiseSource(request.seed ?? 7);
    const latents = new Float32Array(maxPositions * width);
    const textSteps = Math.ceil(tokens.length / textWindow);
    let baseState, positive, negative, frames = 0;
    const speech = (prefix, state, hidden, text) => {
      const count = hidden.dims[1];
      if (!bounded(count, maxPositions)) throw new Error("Invalid VibeVoice hidden state.");
      return speechStep(voice, prefix, state, { hidden_in: hidden,
        type_ids: ints(ort, new Uint8Array(count).fill(+text), [1, count]) }, signal);
    };
    for (let window = 0; frames < maxPositions; window++) {
      if (window < textSteps) {
        const ids = tokens.subarray(window * textWindow, (window + 1) * textWindow);
        baseState = await baseStep(voice, "base", baseState, { input_ids: ints(ort, ids, [1, ids.length]) }, signal);
        positive = await speech("tts", positive, baseState.hidden, true);
      }
      progress?.(Math.min(99, Math.floor(100 * (window + 1) / textSteps)));
      for (let i = 0; i < speechWindow; i++) {
        signal?.throwIfAborted();
        const { embed, latent } = await diffusion.run({ noise: f32(ort, noise(), [1, width]), cfg_scale: guidance,
          positive: positive.hidden, negative: negative?.hidden ?? voice.get("neg_tts.hidden") });
        if (latent?.type !== "float32" || latent.data.length !== width) throw new Error("Invalid VibeVoice latent.");
        positive = await speech("tts", positive, embed, false);
        negative = await speech("neg_tts", negative, embed, false);
        latents.set(latent.data, frames++ * width);
        if (positive.eos?.type !== "float32" || !Number.isFinite(positive.eos.data[0])) throw new Error("Invalid VibeVoice end state.");
        if (positive.eos.data[0] > 0.5 || positive.present_key_0.dims[2] >= maxPositions || frames >= maxPositions) {
          signal?.throwIfAborted();
          const { audio } = await decoder.run({ latents: f32(ort, latents.subarray(0, frames * width), [1, frames, width]) });
          if (audio?.type !== "float32" || !audio.data.length || audio.data.some(x => !Number.isFinite(x))) {
            throw new Error("Invalid VibeVoice samples.");
          }
          return { rate, bytes: wav([audio.data], rate, x => Math.floor(0.5 + 32767 * Math.max(-1, Math.min(1, x)))) };
        }
      }
    }
    throw new Error("VibeVoice did not finish.");
  };
}
