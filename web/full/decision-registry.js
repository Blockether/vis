import pin from "./inference/gliner-pin.js";

const reference = `sha256-${pin.sha256}`;
const registered = { model_ref: reference, model_id: pin.id, revision: pin.revision };
const archive = "gliner.zip";
const marker = "ready";
const lockName = "vis-decision-import-v1";
const aliasPattern = /^[a-z][a-z0-9-]{0,63}$/;
let active;
let engine;
let phase = 1;

async function optional(open) {
  try { return await open(); }
  catch (error) { if (error.name !== "NotFoundError") throw error; }
}

async function directory(create = false) {
  const root = await navigator.storage.getDirectory();
  return optional(() => root.getDirectoryHandle("vis-decisions-v1", { create }));
}

async function file(dir, name) {
  const entry = await optional(() => dir.getFileHandle(name));
  return entry?.getFile();
}

async function installed(dir) {
  if (!dir || !await optional(() => dir.getFileHandle(marker))) return undefined;
  const zip = await file(dir, archive);
  return zip?.size === pin.bytes ? zip : undefined;
}

async function stop(upload, keep = false) {
  if (active !== upload || upload.stopping) return;
  upload.stopping = true;
  clearTimeout(upload.timer);
  try {
    upload.access?.close();
    if (!keep && !upload.existing) await optional(() => upload.dir.removeEntry(archive));
  } finally {
    active = undefined;
    upload.release();
  }
}

function touch(upload) {
  clearTimeout(upload.timer);
  upload.timer = setTimeout(() => { void stop(upload).catch(() => {}); }, 60_000);
}

function begin({ id, sha }) {
  if (sha !== pin.sha256) return { error: "invalid-bundle" };
  if (active) return { error: "capacity-exceeded" };
  return new Promise((resolve, reject) => {
    navigator.locks.request(lockName, { ifAvailable: true }, async lock => {
      if (!lock) return resolve({ error: "capacity-exceeded" });
      const dir = await directory(true);
      const existing = Boolean(await installed(dir));
      let access;
      if (!existing) {
        await optional(() => dir.removeEntry(marker));
        access = await (await dir.getFileHandle(archive, { create: true })).createSyncAccessHandle();
        try { access.truncate(0); } catch (error) { access.close(); throw error; }
      }
      await new Promise(release => {
        active = { id, dir, existing, access, release, offset: 0 };
        touch(active);
        resolve({});
      });
    }).catch(reject);
  });
}

function writing({ id }) {
  if (!active || active.id !== id || active.finishing || active.stopping) throw new Error("No active decision upload.");
  return active;
}

function part(data, bytes) {
  const upload = writing(data);
  if (!(bytes instanceof Uint8Array) || bytes.length < 1 || bytes.length > 1024 * 1024
      || bytes.length > pin.bytes - upload.offset) throw new Error("Invalid decision upload chunk length.");
  if (upload.access) {
    for (let at = 0; at < bytes.length;) {
      const count = upload.access.write(bytes.subarray(at), { at: upload.offset + at });
      if (count < 1) throw new Error("Could not write decision upload chunk.");
      at += count;
    }
  }
  upload.offset += bytes.length;
  touch(upload);
  return {};
}

async function load(zip) {
  phase = 2;
  try {
    engine = await (await import("./gliner.js")).loadGliner(zip);
    phase = 3;
    return engine;
  } catch (error) {
    phase = 1;
    throw error;
  }
}

async function finish(data) {
  const upload = writing(data);
  upload.finishing = true;
  clearTimeout(upload.timer);
  let keep = false;
  try {
    if (upload.offset !== pin.bytes) return { error: "invalid-archive" };
    if (upload.access) {
      upload.access.flush();
      upload.access.close();
      upload.access = undefined;
    }
    if (!engine) await load(await file(upload.dir, archive));
    // No model or alias is visible until the graph has returned a real answer.
    await upload.dir.getFileHandle(marker, { create: true });
    keep = true;
    return { installed: true, model_ref: reference, revision: pin.revision };
  } finally { await stop(upload, keep); }
}

async function alias(dir, name) {
  if (!dir || !aliasPattern.test(name)) return null;
  const stored = await file(dir, `alias-${name}`);
  if (!stored) return null;
  if (stored.size !== reference.length || await stored.text() !== reference) throw new Error("Invalid decision alias.");
  return { alias: name, model_ref: reference };
}

function activate({ name, target, expected }) {
  if (target !== reference || !aliasPattern.test(name)) return null;
  return navigator.locks.request(`${lockName}-${name}`, async () => {
    const dir = await directory();
    if (!await installed(dir)) return null;
    const current = await alias(dir, name);
    if ((current?.model_ref ?? null) !== expected) return { error: "alias-conflict" };
    const entry = await dir.getFileHandle(`alias-${name}`, { create: true });
    const stream = await entry.createWritable();
    try { await stream.write(reference); await stream.close(); }
    catch (error) { await stream.abort().catch(() => {}); throw error; }
    return { alias: name, model_ref: reference };
  });
}

export async function registry(op, data, bytes) {
  switch (op) {
    case "decision-begin": return begin(data);
    case "decision-part": return part(data, bytes);
    case "decision-finish": return finish(data);
    case "decision-discard":
      if (active?.id === data.id && !active.finishing) await stop(active);
      return {};
    case "decision-activate": return activate(data);
  }
  const dir = await directory();
  const zip = await installed(dir);
  switch (op) {
    case "decision-versions": return zip ? [registered] : [];
    case "decision-resolve": return zip && (data.name === reference || await alias(dir, data.name)) ? registered : null;
    case "decision-alias": return zip ? alias(dir, data.name) : null;
    case "decision-gliner-state": return zip && [pin.id, reference].includes(data.model) ? phase : 0;
    case "decision-gliner":
      if (!zip || ![pin.id, reference].includes(data.model_ref)) return { absent: true };
      return (engine ?? await load(zip))(data);
    default: throw new Error("Unknown decision operation.");
  }
}
