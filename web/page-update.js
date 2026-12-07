import { closeStorage, storeLock } from "./storage.js";

export async function rotateStore(problem) {
  closeStorage();
  // Wait for the worker and its OPFS handles to release the writer lock.
  try { await navigator.locks.request(storeLock, {signal: AbortSignal.timeout(3000)}, () => {}); }
  catch { throw problem("store-busy", "The previous database worker did not close."); }
}

function installed(registration, script) {
  const worker = registration.installing;
  if (worker?.scriptURL !== script) return;
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => finish(new Error("The gateway worker did not install.")), 10_000);
    function finish(error) {
      clearTimeout(timer);
      worker.removeEventListener("statechange", check);
      if (error) reject(error);
      else resolve(undefined);
    }
    function check() {
      if (worker.state === "redundant") finish(new Error("The gateway worker could not install."));
      else if (worker.state !== "installing") finish();
    }
    worker.addEventListener("statechange", check);
    check();
  });
}

/** Drain or park active turns before the caller reloads the document. */
export async function prepareReload(handoff, problem, token, options = { timeout_ms: 5000, grace_ms: 2000 }) {
  const response = await fetch("/v1/admin/drain", {method: "POST", headers: {
    authorization: `Bearer ${token}`, "x-vis-protocol": "24", "content-type": "application/json",
  }, body: JSON.stringify(options)});
  if (!response.ok || (await response.json()).running !== 0) {
    throw problem("gateway-busy", "The gateway did not finish its active turns.");
  }
  await handoff(token);
}

// An installed Worker waits until the current gateway has saved its writes.
export async function requestUpdate(registration, script, handoff, update) {
  if (update) await registration.update();
  await installed(registration, script);
  const next = registration.waiting;
  if (next?.scriptURL !== script) return;
  await handoff();
  next.postMessage({ type: "vis-activate" });
  return next;
}
