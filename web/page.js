import { storagePort } from "./storage.js";

function problem(code, message) {
  return Object.assign(new Error(message), { code });
}

function send(worker, data, ports = [], timeout = 10_000) {
  const channel = new MessageChannel();
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => finish(problem("gateway-busy", "The gateway did not answer.")), timeout);
    function finish(error) {
      clearTimeout(timer);
      channel.port1.close();
      if (error) reject(error);
      else resolve(undefined);
    }
    channel.port1.onmessage = ({ data }) => finish(data === true ? undefined
      : problem(data?.error ?? "gateway-unavailable", "The browser gateway could not start or hand off."));
    try { worker.postMessage(data, [channel.port2, ...ports]); }
    catch (error) { finish(error); }
  });
}

/** Drain or park active turns before the caller reloads the document. */
export async function prepareReload(token, options) {
  return (await import("./page-update.js")).prepareReload(send, problem, token, options);
}

/** Start the gateway for this tab. The update option checks for a new build. */
export async function start(token, durable = false, provider, runtimePort, { update = false } = {}) {
  if (runtimePort && (!durable || !provider?.runtime || provider.runtime.url)) {
    throw new Error("Select one Worker or remote session runtime.");
  }
  if (provider && !durable) throw new Error("Browser turns need durable storage.");
  const workers = navigator.serviceWorker;
  const script = new URL(provider ? "/turn-worker.js" : "/worker.js", location.href).href;
  const registration = await workers.register(script, { type: "module", updateViaCache: "none" });
  const next = workers.controller && (update || registration.installing || registration.waiting)
    ? await (await import("./page-update.js")).requestUpdate(workers, registration, script, token, send, update)
    : undefined;
  if (workers.controller?.scriptURL !== script || (next && workers.controller !== next)) {
    await new Promise((resolve, reject) => {
      const timer = setTimeout(() => finish(new Error("The gateway worker did not activate.")), 10_000);
      function finish(error) {
        clearTimeout(timer);
        workers.removeEventListener("controllerchange", check);
        if (error) reject(error);
        else resolve(undefined);
      }
      function check() {
        if (workers.controller?.scriptURL === script && (!next || workers.controller === next)) finish();
      }
      workers.addEventListener("controllerchange", check);
      // A restored registration can already be active before this document is controlled.
      if (registration.active?.scriptURL === script) registration.active.postMessage({type:"vis-claim"});
      check();
    });
  }
  if (next && durable) await (await import("./page-update.js")).rotateStore(problem);
  const ports = durable ? [storagePort()] : [];
  if (runtimePort) ports.push(runtimePort);
  await send(workers.controller, { type: "vis-start", token, provider }, ports);
}
