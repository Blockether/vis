import { findModel, piperSample, status as availability, usesVoiceClips, voices } from "./speech-catalog.js";
import { installed, pack } from "./model-store.js";
import { wav } from "./wave.js";

const jobs = new Map();
const models = new Map();
const readySamples = new Set();
const life = 10 * 60 * 1000;
let tail = Promise.resolve();
const clips = () => import("./voice-clips.js");
const laya = "laya-typed-decisions";
let decision;
let decisionState = 1;

async function decide(data) {
  const files = await pack(laya);
  if (!files) return { absent: true };
  if (!decision) {
    decisionState = 2;
    try {
      decision = await (await import("./laya.js")).loadLaya(files);
      decisionState = 3;
    } catch (error) {
      decisionState = 1;
      throw error;
    }
  }
  return decision(data);
}

function state(data) {
  const [id] = findModel(data) ?? [];
  const available = availability(data);
  return available.status === "absent" ? models.get(id)?.state ?? available : available;
}

function prepare(data) {
  const [id, model] = findModel(data) ?? [];
  const stateNow = state(data);
  if (["unavailable", "downloading", "ready"].includes(stateNow.status) || !id) return stateNow;
  if (model["is-opt-in"] && !data.license_accepted) {
    return { status: "failed", error: `Accept ${model.license} before downloading ${id}.` };
  }
  const pending = { state: { status: "downloading", phase: "downloading", progress: 0 } };
  models.set(id, pending);
  // Model sessions and model memory belong to this worker only.
  pending.load = tail.then(async () => {
    const files = await pack(id);
    if (model.engine === "pocket-tts") return (await import("./pocket.js")).loadPocket(files, await pack("pocket-voice-clips"));
    if (id === "vibevoice-realtime-0.5b-int8") return (await import("./vibevoice.js")).loadVibeVoice(files);
    if (model.engine === "piper") return (await import("./piper.js")).loadPiper(files);
    return (await import("./parakeet.js")).loadParakeet(files);
  }).then(run => {
    pending.state = { status: "ready" };
    return run;
  }, () => {
    pending.state = { status: "failed", error: `Could not load the pinned model ${id}.` };
    return undefined;
  });
  tail = pending.load.then(() => {});
  return pending.state;
}

function runModel(request, signal) {
  const [id] = findModel(request) ?? [];
  const model = models.get(id);
  const pending = tail.then(async () => {
    if (signal?.aborted) throw new Error("Speech job cancelled.");
    const run = await model?.load;
    if (!run) throw new Error("The speech model is not installed");
    return run;
  });
  return pending;
}

function serialize(call, work) {
  const pending = call.then(work);
  tail = pending.catch(() => {});
  return pending;
}

function forget(id) {
  const job = jobs.get(id);
  if (!job) return;
  jobs.delete(id);
  job.abort.abort();
  for (const resolve of job.wait) resolve(null);
  job.wait.clear();
}

function advance(job, phase, progress, extra) {
  if (job.abort.signal.aborted) return;
  job.row = { ...job.row, phase, progress, updated_at: Date.now(), is_done: ["done", "failed"].includes(phase), ...extra };
  job.revision++;
  const update = { row: job.row, revision: job.revision };
  for (const resolve of job.wait) resolve(update);
  job.wait.clear();
}

function room(at) {
  for (const [id, job] of jobs) if (job.row.is_done && at - job.row.updated_at >= life) forget(id);
  if (jobs.size < 64) return true;
  const oldest = [...jobs.values()].filter(job => job.row.is_done).sort((a, b) => a.row.updated_at - b.row.updated_at)[0];
  if (!oldest) return false;
  forget(oldest.row.id);
  return true;
}

function submit(request, input) {
  const { direction, engine, voice } = request;
  const stateNow = state(request);
  if (stateNow.status === "unavailable") return { unavailable: stateNow.reason };
  const at = Date.now();
  if (!room(at)) return { unavailable: "There are too many active speech jobs" };
  const id = `vj_${crypto.randomUUID().replaceAll("-", "")}`;
  const row = { id, direction, engine, phase: "queued", progress: 0, is_done: false, created_at: at, updated_at: at };
  if (voice) row.voice = voice;
  const job = { row, revision: 0, wait: new Set(), abort: new AbortController() };
  jobs.set(id, job);
  const signal = job.abort.signal;
  const synthesis = direction === "synthesize";
  const phase = synthesis ? "synthesizing" : "transcribing";
  void serialize(runModel(request, signal), async run => {
    advance(job, "preparing", 0);
    advance(job, phase, 0);
    const result = await run(synthesis ? request.text : input, progress => advance(job, phase, progress), signal, request);
    if (signal.aborted) return;
    if (synthesis) {
      job.audio = result.bytes;
      advance(job, "done", 100, { audio: { media_type: "audio/wav", bytes: result.bytes.length, sample_rate: result.rate } });
    } else advance(job, "done", 100, result);
  }).catch(() => {
    advance(job, "failed", job.row.progress, { error: stateNow.status === "absent" ? "The speech model is not installed" : "The browser speech job failed" });
  });
  return row;
}

async function call(op, data, input) {
  if (data?.engine === "pocket-tts-local" && ["prepare", "status", "submit", "synthesize"].includes(op)) {
    data.reference = await (await clips()).voiceClip((data.voice ?? "alba").trim());
  }
  if (op.startsWith("decision-") && op !== "decision-state") {
    const use = async () => (await import("./decision-registry.js")).registry(op, data, input);
    return op === "decision-gliner" || op === "decision-finish" ? serialize(tail, use) : use();
  }
  switch (op) {
    case "decision-state": return await pack(laya) ? decisionState : 0;
    case "decide": return serialize(tail, () => decide(data));
    case "prepare": return prepare(data);
    case "status": return state(data);
    case "voices": {
      const builtIn = voices(data, state, id => readySamples.has(id));
      if (!usesVoiceClips(data.engine)) return builtIn;
      const imported = await (await clips()).voiceClips();
      const ids = new Set(imported.map(row => row.id));
      return builtIn.filter(row => !ids.has(row.id)).concat(imported);
    }
    case "import-clip": return (await clips()).importClip(input, data);
    case "edit-clip": return (await clips()).editClip(data.id, data.changes);
    case "forget-clip": return (await clips()).forgetClip(data.id);
    case "sample-clip": {
      if (piperSample(data.engine, data.id)) {
        const sample = await installed((await pack("voice-samples"))[`${data.id}.wav`]);
        readySamples.add(data.id);
        return sample;
      }
      if (!usesVoiceClips(data.engine)) return null;
      const clip = await (await clips()).voiceClip(data.id);
      return clip ? new Uint8Array(await clip.audio.arrayBuffer()) : null;
    }
    case "submit": return submit(data, input);
    case "recognize-pcm": {
      if (!(input instanceof Uint8Array) || input.length < 2 || input.length > 1_440_000 || input.length % 2) throw new Error("Invalid live PCM.");
      const view = new DataView(input.buffer, input.byteOffset, input.byteLength);
      const samples = Int16Array.from({ length: input.length / 2 }, (_, i) => view.getInt16(i * 2, true));
      return serialize(runModel(data), run => run(wav([samples], 24000, sample => sample)));
    }
    case "synthesize": return serialize(runModel(data), async run => (await run(data.text, undefined, undefined, data)).bytes);
    case "job": return jobs.get(data.id)?.row ?? null;
    case "forget": forget(data.id); return null;
    case "audio": return jobs.get(data.id)?.audio?.slice() ?? null;
    case "next": {
      const job = jobs.get(data.id);
      if (!job) return null;
      if (job.revision !== data.revision) return { row: job.row, revision: job.revision };
      if (job.row.is_done) return null;
      return new Promise(resolve => job.wait.add(resolve));
    }
    default: throw new Error("Unknown inference operation.");
  }
}

self.onmessage = async ({ data: { id, op, args, bytes } }) => {
  try {
    const result = await call(op, JSON.parse(args), bytes);
    const output = result instanceof Uint8Array ? result : result === null && (op === "audio" || op === "sample-clip") ? null : JSON.stringify(result);
    self.postMessage({ id, output }, output instanceof Uint8Array ? [output.buffer] : []);
  } catch { self.postMessage({ id }); }
};
