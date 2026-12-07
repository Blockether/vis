/** @type {Worker | undefined} */
let owner;
export const storeLock = "vis-opfs-store-v1";

export function closeStorage() {
  owner?.terminate();
  owner = undefined;
}

// The page owns the dedicated worker. Each Service Worker generation receives
// a new port. Do not retry writes with an unknown outcome across generations.
export function storagePort() {
  if (!owner) {
    const worker = new Worker("/storage-worker.js", { type: "module" });
    owner = worker;
    worker.onmessage = ({ data }) => {
      if (data !== "store-failed") return;
      worker.terminate();
      if (owner === worker) owner = undefined;
    };
  }
  const { port1, port2 } = new MessageChannel();
  owner.postMessage("vis-store", [port2]);
  return port1;
}

/** @param {MessagePort} port */
export function connectStore(port) {
  let id = 0;
  let closed = false;
  /** @type {Map<number, {resolve: (reply: string) => void, reject: (error: Error) => void}>} */
  const pending = new Map();
  const ready = /** @type {Promise<void>} */ (new Promise((resolve, reject) => {
    const timer = setTimeout(() => reject(new Error("The database worker did not answer.")), 10_000);
    port.onmessage = ({ data }) => {
      if (data === "ready" || data === "unavailable") {
        clearTimeout(timer);
        if (data === "ready") resolve();
        else reject(new Error("The database is not available."));
      } else if (Array.isArray(data)) pending.get(data[0])?.resolve(data[1]);
      else if (typeof data?.error === "string") {
        clearTimeout(timer);
        reject(Object.assign(new Error("The database is not available."), { code: data.error }));
      }
    };
  }));
  async function call(/** @type {string} */ text) {
    await ready;
    if (closed || pending.size >= 64) throw new Error("The database worker is not available.");
    const key = ++id;
    let timer;
    try {
      return await new Promise((resolve, reject) => {
        pending.set(key, { resolve, reject });
        timer = setTimeout(() => reject(new Error("The database worker did not answer.")), 10_000);
        port.postMessage([key, text]);
      });
    } finally {
      clearTimeout(timer);
      pending.delete(key);
    }
  }
  function close() {
    closed = true;
    port.close();
    for (const { reject } of pending.values()) reject(new Error("The database owner changed."));
  }
  return { ready, call, close };
}
