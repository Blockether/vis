import { closeStorage, storagePort } from "./storage.js";
import { remoteResponse } from "./route.js";
import { servePageFetch } from "./page-fetch.js";

const workers = navigator.serviceWorker;
let engine, alive, release, pulse, owner, pending = 0;
// Event streams that the owner page can read without the HTTP router.
const streams = ["/v1/events", "/v1/attach"];
const engineKey = "vis-gateway-engine";
// True when the browser can keep the gateway after this document unloads.
let outlives = false;

workers?.addEventListener("message", ({source, data, ports:[port]}) => {
  if (!port || source !== workers.controller || data?.type !== "vis-route") return;
  if (engine) engine.postMessage({...data, http:true}, [port]);
  else { port.postMessage({ready:false}); port.close(); }
});

function stopEngine() {
  alive?.abort();
  engine?.terminate();
  engine = undefined;
  clearInterval(pulse);
  pulse = undefined;
  pending = 0;
}

/** Close the gateway that belongs to this page. */
export function stop() {
  stopEngine();
  closeStorage();
  release?.();
  release = undefined;
}

async function acquire(durable) {
  await new Promise((resolve, reject) => {
    void navigator.locks.request("vis-gateway-owner", {ifAvailable:true}, lock => {
      if (!lock) return reject(problem(durable ? "store-busy" : "gateway-busy", "Another page owns the gateway."));
      return new Promise(done => { release = done; resolve(); });
    }).catch(reject);
  });
}

/** Open an event stream from this page's gateway without crossing the HTTP router. */
export function openEvents(path, options) {
  const signal = engine && AbortSignal.any([alive.signal, ...(options?.signal ? [options.signal] : [])]);
  const request = new Request(new URL(path, location.href), {...options, ...(signal ? {signal} : {})});
  const url = new URL(request.url);
  if (url.origin !== location.origin || !streams.includes(url.pathname) || request.method !== "GET") {
    throw new TypeError("Select the local gateway event stream.");
  }
  if (!engine) return fetch(request);
  const {port1, port2} = new MessageChannel();
  engine.postMessage({type:"vis-route", samePage:true}, [port2]);
  return remoteResponse(port1, request);
}

function openEngine(script) {
  const port = connectEngine(script);
  const worker = {
    postMessage: (data, transfer) => port.postMessage(data, transfer),
    terminate() {
      if (port.terminate) return port.terminate();
      // A shared gateway can serve a later document. Close it only on purpose.
      port.postMessage({type:"vis-close", token:owner});
      port.close();
      forgetEngine();
    },
  };
  port.onmessage = ({data}) => {
    if (worker !== engine) return;
    pending += data;
    if (pending && pulse === undefined) {
      pulse = setInterval(() => workers.controller?.postMessage({type:"vis-pulse"}), 10_000);
    } else if (!pending) {
      clearInterval(pulse);
      pulse = undefined;
    }
  };
  return worker;
}

// Where the browser keeps a SharedWorker after its last document unloads, a
// reload of this tab finds the same gateway and its running turns.
function connectEngine(script) {
  if (typeof SharedWorker !== "function") return new Worker(script, {type:"module"});
  let name;
  try {
    name = sessionStorage.getItem(engineKey) ?? crypto.randomUUID();
    sessionStorage.setItem(engineKey, name);
  } catch { name = crypto.randomUUID(); }
  // A browser reads only the options that it knows.
  return new SharedWorker(script, {type:"module", name,
    get extendedLifetime() { outlives = true; return true; }}).port;
}

function forgetEngine() {
  try { sessionStorage.removeItem(engineKey); } catch { /* The next name is random. */ }
}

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
  await (await import("./page-update.js")).prepareReload(handoff, problem, token, options);
  // The next document loads a new gateway script. Do not keep the drained one.
  stopEngine();
}

function handoff(token) {
  const target = engine ?? workers.controller;
  if (target && (engine || !target.scriptURL.endsWith("/router.js"))) {
    return send(target, {type:"vis-handoff", token}, [], 30_000);
  }
}

/** Start the gateway for this tab. The update option checks for a new build. */
export async function start(token, durable = false, provider, runtimePort, { update = false } = {}) {
  if (runtimePort && (!durable || !provider?.runtime || provider.runtime.url)) {
    throw new Error("Select one Worker or remote session runtime.");
  }
  if (provider && !durable) throw new Error("Browser turns need durable storage.");
  const first = !release;
  if (first) await acquire(durable);
  try { await launch(token, durable, provider, runtimePort, update); }
  catch (error) { if (first) stop(); throw error; }
}

let script;
async function launch(token, durable, provider, runtimePort, update) {
  const engineScript = provider ? "/turn-worker.js" : "/worker.js";
  const router = new URL("/router.js", location.href).href;
  const registration = await workers.register(router, { type: "module", updateViaCache: "none" });
  const next = workers.controller && (update || registration.installing || registration.waiting)
    ? await (await import("./page-update.js")).requestUpdate(registration, router, () => handoff(token), update)
    : undefined;
  if (workers.controller?.scriptURL !== router || (next && workers.controller !== next)) {
    await new Promise((resolve, reject) => {
      const timer = setTimeout(() => finish(new Error("The gateway worker did not activate.")), 10_000);
      function finish(error) {
        clearTimeout(timer);
        workers.removeEventListener("controllerchange", check);
        if (error) reject(error);
        else resolve(undefined);
      }
      function check() {
        if (workers.controller?.scriptURL === router && (!next || workers.controller === next)) finish();
      }
      workers.addEventListener("controllerchange", check);
      // A restored registration can already be active before this document is controlled.
      if (registration.active?.scriptURL === router) registration.active.postMessage({type:"vis-claim"});
      check();
    });
  }
  if (engine && (next || engineScript !== script)) {
    if (!next) await handoff(token);
    stopEngine();
    if (durable) await (await import("./page-update.js")).rotateStore(problem);
  }
  if (!engine) {
    alive = new AbortController();
    engine = openEngine(engineScript);
    script = engineScript;
  }
  const ports = durable ? [storagePort()] : [];
  if (runtimePort) ports.push(runtimePort);
  owner = token;
  // A gateway that stops with this page sends provider requests from the page.
  // A gateway that outlives the page keeps them, so they survive a reload.
  if (!outlives) {
    const fetcher = new MessageChannel();
    servePageFetch(fetcher.port1);
    engine.postMessage({type:"vis-fetch"}, [fetcher.port2]);
  }
  await send(engine, { type: "vis-start", token, provider }, ports);
}
