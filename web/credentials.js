// The key is not exportable. OPFS receives only ciphertext and a random IV.
const KEY = "provider-wrap";
const SIZE = 16 * 1024;
const encode = value => new TextEncoder().encode(value);
function done(request) {
  return new Promise((resolve, reject) => {
    request.onsuccess = () => resolve(request.result);
    request.onerror = () => reject(new Error("The credential key store is not available."));
  });
}
function commit(transaction) {
  return new Promise((resolve, reject) => {
    transaction.oncomplete = resolve;
    transaction.onabort = transaction.onerror = () => reject(new Error("Cannot store the credential key."));
  });
}
async function key(create) {
  return navigator.locks.request("vis-provider-wrap", async () => {
    const request = indexedDB.open("vis-credential-key", 1);
    request.onupgradeneeded = () => request.result.createObjectStore("keys");
    const db = await done(request);
    try {
      const existing = await done(db.transaction("keys").objectStore("keys").get(KEY));
      if (existing || !create) return existing;
      const generated = await crypto.subtle.generateKey({name:"AES-GCM",length:256}, false, ["encrypt","decrypt"]);
      const writing = db.transaction("keys", "readwrite");
      const saved = commit(writing);
      writing.objectStore("keys").add(generated, KEY);
      await saved;
      return generated;
    } finally { db.close(); }
  });
}
function context(provider) { return encode(JSON.stringify([1,provider.id,provider.endpoint ?? ""])); }
async function location(provider, create) {
  const root = await navigator.storage.getDirectory();
  const scope = context(provider);
  const sum = new Uint8Array(await crypto.subtle.digest("SHA-256", scope));
  const name = [...sum].map(n=>n.toString(16).padStart(2,"0")).join("") + ".gcm";
  return [await root.getDirectoryHandle(".vis-credentials",{create}),name,scope];
}
export async function saveCredential(provider, credential) {
  const bytes = encode(credential);
  if (!bytes.length || bytes.length > SIZE || provider.relay) throw new Error("Invalid provider key.");
  const [dir,name,associated] = await location(provider,true);
  const iv = crypto.getRandomValues(new Uint8Array(12));
  const sealed = new Uint8Array(await crypto.subtle.encrypt({name:"AES-GCM",iv,additionalData:associated}, await key(true), bytes));
  const file = await (await dir.getFileHandle(name,{create:true})).createWritable();
  try {
    await file.write(new Blob([iv,sealed]));
    await file.close();
  } catch (error) {
    await file.abort().catch(() => {});
    throw error;
  }
}
export async function loadCredential(provider) {
  if (provider.relay) return undefined;
  try {
    const [dir,name,associated] = await location(provider,false);
    const file = await (await dir.getFileHandle(name)).getFile();
    if (file.size < 29 || file.size > SIZE + 28) throw new Error("Invalid wrapped credential.");
    const bytes = new Uint8Array(await file.arrayBuffer());
    const wrap = await key(false);
    if (!wrap) throw new Error("The credential key was removed.");
    const result = await crypto.subtle.decrypt({name:"AES-GCM",iv:bytes.slice(0,12),additionalData:associated}, wrap, bytes.slice(12));
    return new TextDecoder("utf-8",{fatal:true}).decode(result);
  } catch (error) {
    if (error?.name === "NotFoundError") return undefined;
    throw error;
  }
}
export async function forgetCredential(provider) {
  try {
    const [dir,name] = await location(provider,false);
    await dir.removeEntry(name);
  } catch (error) {
    if (error?.name !== "NotFoundError") throw error;
  }
}
