/// <reference lib="webworker" />
import { answer, readBody } from "./transport.js";
import { connectStore } from "./storage.js";
import { receiveBody } from "./route.js";
import { setPagePort } from "./page-fetch.js";

const worker = self;
// Both editions use the same request and store boundary.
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

  // A dedicated worker has one page. A shared worker gets a port for each page.
  if ("onconnect" in worker) {
    worker.addEventListener("connect", ({ports: [page]}) => {
      page.onmessage = event => receive(event, page);
    });
  } else worker.addEventListener("message", event => receive(event, worker));

  function receive(event, peer) {
    if (event.data?.type === "vis-fetch" && event.ports[0]) {
      setPagePort(event.ports[0]);
      return;
    }
    if (event.data?.type === "vis-close") {
      // Only the page that started this gateway can stop a shared instance.
      if (token === undefined || event.data.token === token) worker.close();
      return;
    }
    const { ports: [reply, storage, runtime], data } = event;
    if (!reply) return;
    if (data?.type === "vis-route") {
      reply.onmessage = ({ data: request }) => { void route(reply, request, data, peer); };
      if (data.http) reply.postMessage({ ready: true });
      return;
    }
    if (typeof data?.token !== "string") return;
    if (data.type === "vis-handoff") {
      if (!starting && (!gateway || token === data.token)) {
        retiring = true;
        handoff ??= settleHandoff().finally(() => { handoff = undefined; });
        void handoff.then(result => { reply.postMessage(result); reply.close(); });
      } else {
        reply.postMessage({ error: "gateway-busy" });
        reply.close();
      }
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
    void (async () => {
      try {
        const shape = data.provider && JSON.stringify(data.provider);
        const digest = shape ? new Uint8Array(await crypto.subtle.digest("SHA-256", new TextEncoder().encode(shape))).join(",") : undefined;
        await connect?.ready;
        // A second launch cannot change the authority of this gateway.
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
        reply.postMessage(true);
      } catch (error) {
        if (runtimeControl !== runtime) runtime?.close();
        if (connect && (!gateway || connect !== store)) connect.close();
        if (!gateway && stamp === generation) token = undefined;
        reply.postMessage({ error: error?.code ?? error?.error ?? "gateway-unavailable" });
      } finally {
        reply.close();
      }
    })();
  }

  async function route(port, message, routeInfo, peer) {
    const controller = new AbortController();
    let timer;
    let settled = false;
    let sent = false;
    if (routeInfo.http) peer.postMessage(1);
    function lease() {
      clearTimeout(timer);
      if (routeInfo.http && !settled) timer = setTimeout(() => controller.abort(), 30_000);
    }
    function close() {
      try { port.postMessage({end: true}); } finally {
        port.close();
        if (routeInfo.http) peer.postMessage(-1);
      }
    }
    const settle = () => {
      settled = true;
      clearTimeout(timer);
      if (sent) close();
    };
    const upload = ["GET", "HEAD"].includes(message.method) ? undefined : receiveBody(port);
    port.onmessage = ({data}) => {
      if (data?.upload) upload?.receive(data.upload);
      else if (data?.pulse) lease();
      else controller.abort();
    };
    lease();
    let response;
    try {
      const active = gateway;
      if (retiring) response = Response.json({error: {type: "gateway-busy", message: "The gateway is changing workers."}}, {status: 503});
      else if (!active) response = new Response(null, {status: 503});
      else {
        const {url, method, headers} = message;
        const request = {url, method, headers: new Headers(headers), body:upload?.stream, signal:controller.signal};
        requests++;
        let release;
        const done = new Promise(resolve => { release = resolve; });
        if (method !== "GET" && method !== "HEAD") trackWrite(done);
        const finish = () => { requests--; release(); settle(); };
        try {
          response = await answer(await active, request, bodyLimit(), finish);
        } catch (error) {
          if (!settled) finish();
          throw error;
        }
      }
    } catch {
      response = new Response(null, {status: 503});
    }
    const {status, headers, body} = response;
    try {
      port.postMessage({status, headers: [...headers], body}, body ? [body] : []);
      sent = true;
    } catch {
      try { port.postMessage({status:503, headers:[], body:null}); }
      finally { controller.abort(); void body?.cancel().catch(() => {}); }
    } finally {
      if (settled || !sent || retiring || !gateway) {
        clearTimeout(timer);
        close();
      }
    }
  }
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
