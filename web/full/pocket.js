import { installed } from "./model-store.js";
import { ints, session } from "./ort.js";
import { readWav, wav } from "./wave.js";

// The pinned Pocket pack uses SentencePiece unigram scores and byte fallback.
function tokenizer(vocab, scores) {
  const encoder = new TextEncoder();
  const root = new Map();
  for (const [piece, id] of Object.entries(vocab)) {
    let node = root;
    for (const byte of encoder.encode(piece)) {
      if (!node.has(byte)) node.set(byte, new Map());
      node = node.get(byte);
    }
    node.set(-1, [id, Math.fround(scores[piece])]);
  }
  return text => {
    const normalized = text.replaceAll(" ", "▁");
    const bytes = encoder.encode(normalized.startsWith("▁") ? normalized : `▁${normalized}`);
    const best = new Float32Array(bytes.length + 1);
    const ends = new Uint32Array(bytes.length);
    const ids = new Uint32Array(bytes.length);
    for (let i = bytes.length - 1; i >= 0; i--) {
      let node = root;
      best[i] = -Infinity;
      for (let j = i; j < bytes.length; j++) {
        node = node.get(bytes[j]);
        if (!node) break;
        const piece = node.get(-1);
        if (!piece) continue;
        const score = Math.fround(piece[1] + best[j + 1]);
        if (score <= best[i]) continue;
        best[i] = score;
        ids[i] = piece[0];
        ends[i] = j + 1;
      }
      if (ends[i]) continue;
      const fallback = `<0x${bytes[i].toString(16).padStart(2, "0").toUpperCase()}>`;
      best[i] = scores[fallback] + best[i + 1];
      ids[i] = vocab[fallback];
      ends[i] = i + 1;
    }
    const tokens = [];
    for (let i = 0; i < bytes.length; i = ends[i]) tokens.push(ids[i]);
    return tokens;
  };
}

// Prefer splitting on a space. Also bound one long word by Unicode characters.
function sentences(text) {
  const result = [];
  let chunk = [];
  for (const word of text.trim().split(/\s+/u)) {
    const chars = Array.from(word);
    if (chunk.length && chunk.length + 1 + chars.length > 200) {
      result.push(chunk.join(""));
      chunk = [];
    }
    if (chunk.length) chunk.push(" ");
    for (const char of chars) {
      if (chunk.length === 200) {
        result.push(chunk.join(""));
        chunk = [];
      }
      chunk.push(char);
    }
  }
  if (chunk.length) result.push(chunk.join(""));
  return result;
}

function stateful(ort, graph, offset) {
  const inputs = graph.inputMetadata.slice(offset);
  const outputs = graph.outputNames.slice(offset);
  const constructors = { float32: Float32Array, int64: BigInt64Array, bool: Uint8Array };
  return { reset, step };

  function reset() {
    return inputs.map(({ type, shape }) => {
      const dims = shape.map(size => typeof size === "number" ? size : 1);
      return new ort.Tensor(type, new constructors[type](dims.reduce((a, b) => a * b, 1)), dims);
    });
  }

  async function step(state, args) {
    const feeds = Object.fromEntries(inputs.map(({ name }, i) => [name, state[i]]));
    const result = await graph.run({ ...args, ...feeds });
    for (let i = 0; i < state.length; i++) {
      state[i].dispose();
      state[i] = result[outputs[i]];
    }
    return result;
  }
}

export async function loadPocket(files, clips) {
  const json = async name => JSON.parse(new TextDecoder().decode(await installed(files[name])));
  const encode = tokenizer(await json("vocab.json"), await json("token_scores.json"));
  const graphs = [];
  try {
    for (const name of ["encoder.onnx", "text_conditioner.onnx", "lm_main.int8.onnx", "lm_flow.int8.onnx", "decoder.int8.onnx"]) {
      graphs.push(await session(await installed(files[name])));
    }
  } catch (error) {
    await Promise.allSettled(graphs.map(({ graph }) => graph.release()));
    throw error;
  }
  const [{ ort, graph: encoder }, { graph: text }, { graph: main }, { graph: flow }, { graph: decoder }] = graphs;
  const rate = 24000;
  const voiceCache = new Map();
  const f32 = (data, dims) => new ort.Tensor("float32", data instanceof Float32Array ? data : Float32Array.from(data), dims);
  const lm = stateful(ort, main, 2);
  const mimi = stateful(ort, decoder, 1);

  return async (input, progress, signal, request) => {
    signal?.throwIfAborted();
    const chunks = sentences(input);
    const voiceId = (request.voice ?? "alba").trim();
    const revision = request.reference?.revision;
    let cached = voiceCache.get(voiceId);
    if (!cached || cached.revision !== revision) {
      const bytes = request.reference ? new Uint8Array(await request.reference.audio.arrayBuffer())
        : await installed(clips?.[`voices/${voiceId}.wav`]);
      const { rate: clipRate, data } = readWav(bytes);
      const clip = clipRate === rate ? data.subarray(0, rate * 10)
        : Float32Array.from({ length: Math.min(rate * 10, Math.floor(data.length * rate / clipRate)) }, (_, i) => {
          const at = i * clipRate / rate;
          const lo = Math.floor(at);
          return data[lo] + (data[Math.min(lo + 1, data.length - 1)] - data[lo]) * (at - lo);
        });
      const input = f32(clip, [1, 1, clip.length]);
      let latents;
      try { ({ latents } = await encoder.run({ audio: input })); }
      finally { input.dispose(); }
      cached?.latents.dispose();
      voiceCache.delete(voiceId);
      if (voiceCache.size >= 8) {
        const oldest = voiceCache.keys().next().value;
        voiceCache.get(oldest).latents.dispose();
        voiceCache.delete(oldest);
      }
      cached = { revision, latents };
      voiceCache.set(voiceId, cached);
    }
    const voice = cached.latents;
    // Native uses random noise. A supplied seed makes repeated runs on this browser deterministic.
    let seed = request.seed === null || request.seed === undefined ? crypto.getRandomValues(new Uint32Array(1))[0] : request.seed;
    const uniform = () => {
      seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
      return (seed + 1) / 4294967297;
    };
    const output = [];
    for (const [index, chunk] of chunks.entries()) {
      const ids = encode(chunk);
      const { embeddings } = await text.run({ token_ids: ints(ort, ids, [1, ids.length]) });
      const mainState = lm.reset();
      let latent;
      try {
        latent = await generate(voice, embeddings, mainState, uniform, signal);
      } finally {
        embeddings.dispose();
        for (const tensor of mainState) tensor.dispose();
      }
      const decoderState = mimi.reset();
      try {
        for (let i = 0; i < latent.length; i += 15 * 32) {
          signal?.throwIfAborted();
          const slice = latent.subarray(i, i + 15 * 32);
          const frame = await mimi.step(decoderState, { latent: f32(slice, [1, slice.length / 32, 32]) });
          output.push(frame.audio_frame.data);
          frame.audio_frame.dispose();
          progress?.(Math.floor(99 * (index + Math.min(1, (i + slice.length) / latent.length)) / chunks.length));
        }
      } finally {
        for (const tensor of decoderState) tensor.dispose();
      }
    }
    return { bytes: wav(output, rate), rate };
  };

  async function generate(voice, embeddings, state, uniform, signal) {
    const sequence = f32([], [1, 0, 32]);
    for (const text_embeddings of [voice, embeddings]) {
      const warmup = await lm.step(state, { sequence, text_embeddings });
      warmup.conditioning.dispose();
      warmup.eos_logit.dispose();
    }
    let cur = new Float32Array(32).fill(NaN);
    const text_embeddings = f32([], [1, 0, 1024]);
    const frames = new Float32Array(500 * 32);
    let eos = -1;
    let step = 0;
    for (; step < 500; step++) {
      signal?.throwIfAborted();
      const { conditioning: c, eos_logit } = await lm.step(state, { sequence: f32(cur, [1, 1, 32]), text_embeddings });
      if (eos < 0 && eos_logit.data[0] > -4) eos = step;
      eos_logit.dispose();
      try {
        if (eos > 0 && step >= eos + 3) break;
        cur = new Float32Array(32);
        for (let i = 0; i < cur.length; i += 2) {
          const radius = Math.sqrt(-1.4 * Math.log(uniform()));
          const angle = 2 * Math.PI * uniform();
          cur[i] = radius * Math.cos(angle);
          cur[i + 1] = radius * Math.sin(angle);
        }
        for (let j = 0; j < 10; j++) {
          const s = Math.fround(j / 10);
          const { flow_dir } = await flow.run({ c, s: f32([s], [1, 1]), t: f32([s + Math.fround(0.1)], [1, 1]), x: f32(cur, [1, 32]) });
          for (let i = 0; i < cur.length; i++) cur[i] += Math.fround(flow_dir.data[i] * Math.fround(0.1));
          flow_dir.dispose();
        }
        frames.set(cur, step * 32);
      } finally { c.dispose(); }
    }
    return frames.subarray(0, step * 32);
  }
}
