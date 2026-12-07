import { pageFetch } from "./page-fetch.js";

/** @typedef {{origins: string[]} | {broker: string, upstream: string, paths: string[]}} Targets */

// The host supplies these targets. Do not expose this port to the guest.
// A broker gets one fixed endpoint and the provider path, not an arbitrary URL.
/** @param {Targets} targets */
export function fetchLease(targets) {
  const origins = new Set("origins" in targets ? targets.origins : []);
  const route = "broker" in targets ? targets : undefined;
  const broker = route ? new URL(route.broker, location.origin) : undefined;
  const paths = new Set(route?.paths ?? []);
  if (broker && (broker.origin !== location.origin || !broker.pathname.startsWith("/broker/")
      || broker.username || broker.password || broker.search || broker.hash)) {
    throw new Error("Use a fixed same-origin broker path.");
  }
  /** @param {string} method @param {string} target @param {string[]} pairs @param {Uint8Array<ArrayBuffer>} bytes */
  return (method, target, pairs, bytes) => {
    const url = new URL(target);
    if (!['https:', 'http:'].includes(url.protocol) || url.username || url.password || url.hash) {
      throw new Error("Invalid provider URL.");
    }
    const headers = new Headers();
    const controller = new AbortController();
    if (broker) {
      const path = url.pathname + url.search;
      if (url.origin !== route?.upstream || path.startsWith("//") || !paths.has(path)) {
        throw new Error("Unknown broker target.");
      }
      headers.set("x-vis-provider-path", path);
      // The broker owns vendor authentication. Reject unsupported methods.
      if (method !== "POST") throw new Error("A broker request must use POST.");
    } else if (!origins.has(url.origin)) {
      throw new Error("Provider origin is not allowed.");
    }
    const denied = new Set(["accept-encoding", "content-length", "connection", "cookie", "host",
      "origin", "referer", "user-agent", "transfer-encoding", "x-vis-provider-path"]);
    for (let i = 0; i < pairs.length; i += 2) {
      const name = pairs[i].toLowerCase();
      if (denied.has(name) || /^(sec-|proxy-|access-control-request-)/.test(name)) continue;
      if (broker && !["content-type", "accept"].includes(name)) continue;
      headers.append(name, pairs[i + 1]);
    }
    /** @type {ReadableStreamDefaultReader<Uint8Array> | undefined} */
    let reader;
    function abort() {
      controller.abort();
      if (reader) {
        void reader.cancel().catch(() => {});
        reader.releaseLock();
        reader = undefined;
      }
    }
    const response = pageFetch(broker ?? url, {
      method, headers, body: bytes.length ? bytes : undefined,
      mode: "cors", cache: "no-store", redirect: "error", credentials: broker ? "same-origin" : "omit",
      signal: controller.signal,
    }).then(reply => {
      if (reply.type === "opaque") throw new Error("Provider response is not visible.");
      reader = reply.body?.getReader();
      return [reply.status, [...reply.headers].flat(), async () => {
        if (!reader) return undefined;
        try {
          const { value, done } = await reader.read();
          if (!done) return value;
          reader.releaseLock();
          reader = undefined;
          return undefined;
        } catch (error) {
          abort();
          throw error;
        }
      }];
    });
    return [abort, response];
  };
}

// Use the same fixed broker for browser-only control requests. Never forward a gateway key.
/** @param {string} path */
export function brokerCall(path) {
  const url = new URL(path, location.origin);
  if (url.origin !== location.origin || !url.pathname.startsWith("/broker/") ||
      url.username || url.password || url.search || url.hash) throw new Error("Use a fixed same-origin broker path.");
  /** @param {string} capability @param {string} body */
  return async (capability, body) => {
    if (!["provider-auth", "provider-metadata", "mcp", "extensions", "workspace"].includes(capability)) throw new Error("Invalid browser capability.");
    const response = await fetch(url, {method:"POST",credentials:"same-origin",redirect:"error",cache:"no-store",
      signal:AbortSignal.timeout(30000),headers:{"content-type":"application/json","x-vis-browser-capability":capability},body});
    if (!response.ok || !response.headers.get("content-type")?.startsWith("application/json")) {
      await response.body?.cancel();
      throw new Error("The browser broker refused the request.");
    }
    const reader = response.body?.getReader();
    const decoder = new TextDecoder("utf-8", {fatal:true});
    let result = "", size = 0;
    try {
      while (reader) {
        const {done, value} = await reader.read();
        if (done) return result + decoder.decode();
        size += value.byteLength;
        if (size > 1024 * 1024) throw new Error("The browser broker response is too large.");
        result += decoder.decode(value,{stream:true});
      }
      throw new Error("The browser broker response is missing.");
    } finally { if (reader) { await reader.cancel().catch(() => {}); reader.releaseLock(); } }
  };
}
