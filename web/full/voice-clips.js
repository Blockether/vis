import { readWav, wav } from "./wave.js";

// One atomic OPFS file holds metadata and the normalized mono WAV. Imported
// clips do not enter the pinned model cache.
const idPattern = /^[a-z0-9-]{1,48}$/;
const maxMetadata = 16_384;
const encoder = new TextEncoder();
const decoder = new TextDecoder("utf-8", { fatal: true });

async function directory(create) {
  const root = await navigator.storage.getDirectory();
  try { return await root.getDirectoryHandle("vis-voice-clips-v1", { create }); }
  catch (error) { if (error.name !== "NotFoundError") throw error; }
}

async function read(dir, id) {
  if (!dir || !idPattern.test(id)) return undefined;
  try {
    const file = await (await dir.getFileHandle(id)).getFile();
    if (file.size < 49 || file.size > maxMetadata + 4 + 30 * 192000 * 2 + 44) return undefined;
    const size = new DataView(await file.slice(0, 4).arrayBuffer()).getUint32(0, true);
    if (!size || size > maxMetadata || file.size < size + 49) return undefined;
    const { row, revision } = JSON.parse(decoder.decode(await file.slice(4, 4 + size).arrayBuffer()));
    if (row?.id !== id || row?.is_imported !== true || typeof revision !== "string") return undefined;
    return { row, revision, audio: file.slice(4 + size) };
  } catch (error) {
    if (error.name !== "NotFoundError" && !(error instanceof SyntaxError) && !(error instanceof TypeError)) throw error;
  }
}

export async function voiceClip(id) { return read(await directory(false), id); }

export async function voiceClips() {
  const dir = await directory(false);
  const rows = [];
  if (dir) {
    for await (const name of dir.keys()) {
      const clip = await read(dir, name);
      if (clip) rows.push({ ...clip.row, is_sample_ready: true });
    }
  }
  return rows.sort((a, b) => a.id < b.id ? -1 : a.id > b.id ? 1 : 0);
}

const underLock = (id, use) => navigator.locks ? navigator.locks.request(`vis-voice-clip-${id}`, use) : use();
async function write(dir, { row, revision, audio }) {
  const data = encoder.encode(JSON.stringify({ row, revision }));
  if (data.length > maxMetadata) throw new Error("The reference clip details are too large");
  const head = new DataView(new ArrayBuffer(4));
  head.setUint32(0, data.length, true);
  const entry = await dir.getFileHandle(row.id, { create: true });
  const stream = await entry.createWritable();
  try { await stream.write(new Blob([head, data, audio])); await stream.close(); }
  catch (error) { await stream.abort().catch(() => {}); throw error; }
  return row;
}

function details(row, changes) {
  for (const [from, to] of [["name", "label"], ["language", "language"], ["text", "clip_text"]]) {
    if (!(from in changes)) continue;
    const text = changes[from]?.trim();
    if (text) row[to] = text;
    else delete row[to];
  }
  row.label ??= row.id;
  return row;
}

export async function importClip(input, args) {
  const label = args.name?.trim() ?? "voice";
  const id = (label.toLowerCase().match(/[a-z0-9]+/g) ?? []).join("-").slice(0, 48);
  if (!id) return { invalid: "A voice needs a name with a letter or a digit in it" };
  if (input.length > 32 * 1024 * 1024) return { invalid: "The reference clip is too large" };
  let pcm;
  try { pcm = readWav(input); } catch { return { invalid: "The WAV must contain 16-bit PCM samples" }; }
  if (pcm.data.length < pcm.rate) return { invalid: "The recording is too short to imitate a voice" };
  const row = details({ id, label, is_imported: true }, args);
  const audio = wav([pcm.data.subarray(0, pcm.rate * 30)], pcm.rate);
  const dir = await directory(true);
  return underLock(id, () => write(dir, { row, revision: crypto.randomUUID(), audio }));
}

export function editClip(id, changes) {
  if (!idPattern.test(id)) return null;
  return underLock(id, async () => {
    const dir = await directory(false);
    const clip = await read(dir, id);
    if (!clip) return null;
    details(clip.row, changes);
    return write(dir, clip);
  });
}

export function forgetClip(id) {
  if (!idPattern.test(id)) return false;
  return underLock(id, async () => {
    const dir = await directory(false);
    if (!await read(dir, id)) return false;
    await dir.removeEntry(id);
    return true;
  });
}
