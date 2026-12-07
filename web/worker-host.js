/// <reference lib="webworker" />
import { answer, readBody } from "./transport.js";
import { connectStore } from "./storage.js";

const worker = /** @type {ServiceWorkerGlobalScope} */ (/** @type {unknown} */ (self));
// Both Service Workers use the same request and store boundary.
export function registerGateway(openGateway, bodyLimit) {
  /** @type {ReturnType<openGateway> | undefined} */
  let gateway;
  /** @type {string | undefined} */
  let token;
  /** @type {ReturnType<typeof connectStore> | undefined} */
  let store;
  let durable = false;
  let generation = 0;
  let requests = 0;
  let providerStamp;
  let runtimeControl;
  let starting = false;
  let owner;
  let retiring = false;
  let handoff;
  const writes = new Set();
  function trackWrite(done) {
    const settled = done.catch(() => {});
    writes.add(settled);
    void settled.then(() => writes.delete(settled));
    return done;
  }
  let automationTimer;
  const running = new Set();
  function holdTurn() {
    let release;
    const pending = new Promise(resolve => { release = resolve; });
    running.add(pending);
    return () => { running.delete(pending); release(); };
  }
  async function finishTurns() {
    while (running.size) await Promise.all(running);
  }

  async function settleHandoff() {
    let timer;
    try {
      const ready = await Promise.race([
        Promise.all(writes).then(finishTurns).then(() => true),
        new Promise(resolve => { timer = setTimeout(() => resolve(false), 25_000); }),
      ]);
      if (ready) return true;
      retiring = false;
      return { error: "gateway-busy" };
    } finally { clearTimeout(timer); }
  }

  worker.addEventListener("activate", event => event.waitUntil(worker.clients.claim()));
  worker.addEventListener("push", event => {
    // Wake is a notification, not authority to execute a turn or open local data.
    if (event.data?.text() !== "vis-wake") return;
    event.waitUntil(worker.registration.showNotification("Vis", {
      body: "Open Vis to check due work.", tag: "vis-wake",
    }));
  });
  worker.addEventListener("notificationclick", event => {
    if (event.notification.tag !== "vis-wake") return;
    event.notification.close();
    // Never open a URL from a push payload.
    const scope = worker.registration.scope;
    event.waitUntil(worker.clients.matchAll({ type: "window" }).then(windows =>
      windows.find(window => window.url === scope)?.focus() ?? worker.clients.openWindow(scope)));
  });
  worker.addEventListener("message", event => {
    const { source, ports: [reply, storage, runtime], data } = event;
    if (!source || !("type" in source) || source.type !== "window"
        || new URL(source.url).origin !== worker.location.origin) return;
    if (data?.type === "vis-claim") {
      event.waitUntil(worker.clients.claim());
      return;
    }
    if (data?.type === "vis-activate") {
      event.waitUntil(worker.skipWaiting());
      return;
    }
    if (!reply || typeof data?.token !== "string") return;
    if (data.type === "vis-handoff") {
      event.waitUntil((async () => {
        const before = owner;
        // A reloaded document has a new client ID but retains the launch token.
        const live = before && before !== source.id && await worker.clients.get(before);
        if (owner === before && !starting && (!before || (!live && token === data.token))) {
          retiring = true;
          handoff ??= settleHandoff().finally(() => { handoff = undefined; });
          reply.postMessage(await handoff);
        } else reply.postMessage({ error: "gateway-busy" });
        reply.close();
      })());
      return;
    }
    if (data.type !== "vis-start") return;
    const wrongRuntime = runtime && (!storage || !data.provider?.runtime || data.provider.runtime.url);
    if (wrongRuntime) {
      runtime?.close();
      storage?.close();
      reply.postMessage(false);
      reply.close();
      return;
    }
    let stamp;
    const connect = storage ? connectStore(storage) : undefined;
    event.waitUntil((async () => {
      try {
        const shape = data.provider && JSON.stringify(data.provider);
        const digest = shape ? new Uint8Array(await crypto.subtle.digest("SHA-256", new TextEncoder().encode(shape))).join(",") : undefined;
        await connect?.ready;
        // A tab which did not acquire the OPFS lock cannot change the active gateway.
        if (token !== undefined && (token !== data.token || durable !== Boolean(storage))) {
          throw { error: "gateway-busy" };
        }
        const replace = gateway && (retiring || providerStamp !== digest || runtime);
        if (replace && (starting || writes.size || running.size || (!retiring && requests))) {
          throw { error: "gateway-busy" };
        }
        stamp = ++generation;
        token = data.token;
        durable = Boolean(storage);
        if (connect) {
          store?.close();
          store = connect;
        }
        if (replace || !gateway) {
          const previous = gateway;
          starting = true;
          const pending = openGateway(data, durable ? text => {
            if (!store) throw new Error("The database worker is not available.");
            return store.call(text);
          } : undefined, loadOpenApi, holdTurn, runtime, loadManual);
          gateway = pending;
          try {
            await pending;
            providerStamp = digest;
            retiring = false;
            runtimeControl?.close();
            runtimeControl = runtime;
          } catch (error) {
            gateway = previous;
            throw error;
          } finally { starting = false; }
        } else await gateway;
        if (durable && automationTimer === undefined) {
          await trackWrite(gateway.then(core => core.automation_tick()));
          // Run the scheduler only while the browser keeps this worker alive.
          automationTimer = setInterval(() => {
            if (!retiring && !starting && gateway) trackWrite(gateway.then(core => core.automation_tick()));
          }, 1000);
        }
        owner = source.id;
        reply.postMessage(true);
      } catch (error) {
        if (runtimeControl !== runtime) runtime?.close();
        if (connect && (!gateway || connect !== store)) connect.close();
        if (!gateway && stamp === generation) token = undefined;
        reply.postMessage({ error: error?.code ?? error?.error ?? "gateway-unavailable" });
      } finally {
        reply.close();
      }
      await finishTurns();
    })());
  });

  worker.addEventListener("fetch", event => {
    const url = new URL(event.request.url);
    if (url.origin !== worker.location.origin || !(url.pathname.startsWith("/v1/")
        || url.pathname.startsWith("/docs/")
        || ["/healthz", "/readyz", "/openapi.json", "/docs", "/metrics"].includes(url.pathname))) return;
    if (retiring) {
      event.respondWith(Response.json({error: {type: "gateway-busy", message: "The gateway is changing workers."}}, {status: 503}));
      return;
    }
    const active = gateway;
    if (!active) {
      event.respondWith(new Response("Open the demo page to start the browser gateway.\n", { status: 503 }));
      return;
    }
    requests++;
    let settle = () => {};
    const done = /** @type {Promise<void>} */ (new Promise(resolve => {
      let settled = false;
      settle = () => { if (!settled) { settled = true; requests--; resolve(); } };
    }));
    if (event.request.method !== "GET" && event.request.method !== "HEAD") trackWrite(done);
    event.waitUntil(done.then(finishTurns));
    event.respondWith(active.then(
      core => answer(core, event.request, bodyLimit(), settle),
      () => { settle(); return new Response(null, { status: 503 }); },
    ));
  });
}

/** @param {string} etag @param {number} size */
async function loadOpenApi(etag, size) {
  // The asset URL is not the API route. Do not intercept or decode it in Fetch.
  const url = new URL("./openapi.json.gz", worker.location.href);
  url.searchParams.set("v", etag);
  const bytes = await asset(url, size);
  if (bytes?.length !== size) throw new Error("OpenAPI asset unavailable.");
  return bytes;
}

function loadManual(file) {
  return asset(new URL(`./vis-docs/${file}`, worker.location.href), 32 * 1024 * 1024);
}

async function asset(url, limit) {
  const response = await fetch(url, { credentials: "omit", redirect: "error", signal: AbortSignal.timeout(15000) });
  if (!response.ok || !response.body) return;
  return readBody(response.body, AbortSignal.timeout(15000), limit);
}
