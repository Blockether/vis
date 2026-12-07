import catalog from "./inference/catalog.js";

const packs = new Set(catalog.packs);
const models = Object.entries(catalog.models);
const clips = catalog.models["pocket-voice-clips"];
const samples = new Set(catalog.piper_samples);
const vibe = "vibevoice-realtime-0.5b-int8";
const unavailable = {
  "vibevoice-asr-local": "The pinned VibeVoice ASR decoder exceeded the 4 GiB browser Wasm memory limit on Chrome.",
  "qwen3-tts-local": "The pinned Qwen CustomVoice model did not load in five minutes on Chrome WebGPU.",
};

export function piperSample(engine, id) { return engine === "piper-local" && samples.has(id); }

export function usesVoiceClips(engine) { return engine === "pocket-tts-local" || engine === "qwen3-tts-local"; }

export function findModel({ engine, voice, reference }) {
  if (engine === "vibevoice-local" && catalog.models[vibe]?.voices.some(row => row.id === (voice ?? "carter"))) {
    return [vibe, catalog.models[vibe]];
  }
  if (engine === "parakeet-local") return models.find(([, row]) => row.engine === "parakeet");
  if (engine === "piper-local") return models.find(([, row]) => row.voice?.id === (voice ?? "kristin").trim());
  if (engine === "pocket-tts-local" && (reference || clips.voices.some(row => row.id === (voice ?? "alba").trim()))) {
    return models.find(([, row]) => row.engine === "pocket-tts");
  }
}

export function status(data) {
  const [id] = findModel(data) ?? [];
  if (id && (!packs.has(id) || data.engine === "pocket-tts-local" && !data.reference && !packs.has("pocket-voice-clips"))) return { status: "unavailable", reason: "The pinned model pack is not staged." };
  if (id && (!globalThis.WebAssembly || !navigator.storage?.getDirectory)) {
    return { status: "unavailable", reason: "The browser needs WebAssembly and OPFS." };
  }
  if (id) return { status: "absent" };
  if (data.engine === "vibevoice-local") return { status: "failed", error: "No VibeVoice voice has this name." };
  if (data.engine === "piper-local") return { status: "failed", error: `Unknown Piper voice: ${data.voice}` };
  if (data.engine === "pocket-tts-local") return { status: "failed", error: `Unknown Pocket voice: ${data.voice}` };
  return { status: "unavailable", reason: unavailable[data.engine] ?? "The browser model is not available." };
}

export function voices({ engine }, state, sampleReady = () => false) {
  if (engine === "pocket-tts-local") return clips.voices.map(({id, label, language}) => ({
    id, label, language, license: clips.license, notice: clips.attribution, source_url: clips["source-url"],
    is_opt_in: false, model: state({ engine, voice: id }),
  }));
  if (engine === "vibevoice-local") return catalog.models[vibe].voices.map(({ id, label, language }) => ({ id, label, language }));
  if (engine !== "piper-local") return [];
  return models.filter(([, row]) => row.engine === "piper").map(([, row]) => {
    const { id, label, language } = row.voice;
    const model = state({ engine, voice: id });
    return { id, label, language, license: row.license, notice: row.notice, source_url: row["source-url"],
      is_opt_in: row["is-opt-in"], model,
      ...(sampleReady(id) ? { is_sample_ready: true } : piperSample(engine, id) ? { is_sample_preparable: true } : {}),
    };
  });
}
