// The release manifest comes from verified archives at package time. There is
// no API that can change its URLs or checksums.
const hex = data => Array.from(new Uint8Array(data), byte => byte.toString(16).padStart(2, "0")).join("");

let manifest;
async function pins() {
  manifest ??= (async () => {
    const response = await fetch(new URL("./inference/manifest.json", import.meta.url), { redirect: "error" });
    if (!response.ok) throw new Error("The browser model manifest is not available.");
    return response.json();
  })().catch(error => { manifest = undefined; throw error; });
  return manifest;
}

export async function pack(id) { return (await pins()).packs[id]; }
export async function espeakPin(name) { return (await pins()).espeak[name]; }

const validLength = (size, pin) => Number.isSafeInteger(size) && size > 0 && size === pin.bytes;
async function valid(buffer, pin) {
  return validLength(buffer.byteLength, pin) && hex(await crypto.subtle.digest("SHA-256", buffer)) === pin.sha256;
}

async function download(url, pin) {
  const response = await fetch(url, { redirect: "error", cache: "no-store" });
  if (!response.ok || !response.body) throw new Error("The browser model file is not available.");
  const bytes = new Uint8Array(pin.bytes);
  const reader = response.body.getReader();
  let offset = 0;
  try {
    for (;;) {
      const { done, value } = await reader.read();
      if (done) break;
      if (offset + value.length > bytes.length) throw new Error("The browser model file is too large.");
      bytes.set(value, offset);
      offset += value.length;
    }
  } finally { await reader.cancel(); }
  if (offset !== bytes.length || !await valid(bytes, pin)) throw new Error("The browser model digest does not match.");
  return bytes;
}

export async function installed(pin, file) {
  if (!/^[a-f0-9]{64}$/.test(pin?.sha256) || !validLength(pin.bytes, pin)) throw new Error("Invalid browser model pin.");
  const root = await navigator.storage.getDirectory();
  const cache = await root.getDirectoryHandle("vis-inference-v1", { create: true });
  const entry = await cache.getFileHandle(pin.sha256, { create: true });
  const read = async () => {
    const stored = await entry.getFile();
    if (stored.size !== pin.bytes) return undefined;
    const bytes = new Uint8Array(await stored.arrayBuffer());
    return await valid(bytes, pin) ? bytes : undefined;
  };
  const install = async () => {
    const cached = await read();
    if (cached) return cached;
    const url = new URL(file ?? `./inference/models/${pin.sha256}`, import.meta.url);
    const bytes = await download(url, pin);
    const access = await entry.createSyncAccessHandle();
    try {
      for (let at = 0; at < bytes.length;) {
        const count = access.write(bytes.subarray(at), { at });
        if (count < 1) throw new Error("The browser could not store the model.");
        at += count;
      }
      access.truncate(bytes.length);
      access.flush();
    } finally { access.close(); }
    return bytes;
  };
  return navigator.locks ? navigator.locks.request(`vis-inference-${pin.sha256}`, install) : install();
}
