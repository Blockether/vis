// Provider requests leave from the owner page when the gateway stops with it.
// Firefox does not close the connection of an aborted Worker Fetch that a
// Service Worker saw. After six cancels, no HTTP/1.1 connection is free.

/** @type {MessagePort | undefined} */
let page;

/** Worker side: use this page port for the next provider requests. */
export function setPagePort(/** @type {MessagePort} */ port) {
  page = port;
}

/** Worker side: Fetch through the owner page. Without a page, Fetch here. */
export function pageFetch(/** @type {URL | string} */ url, /** @type {RequestInit} */ init) {
  const owner = page;
  if (!owner) return fetch(url, init);
  const { signal, headers, ...rest } = init;
  const { port1, port2 } = new MessageChannel();
  return new Promise((resolve, reject) => {
    let done = false;
    const abort = () => {
      port1.postMessage({ abort: true });
      if (done) port1.close();
      else fail(signal?.reason);
    };
    function fail(/** @type {unknown} */ error) {
      done = true;
      signal?.removeEventListener("abort", abort);
      port1.close();
      reject(error);
    }
    // Chromium sends close when the page that holds the other port unloads.
    port1.addEventListener("close", () => { if (!done) fail(new TypeError("The owner page closed.")); });
    port1.onmessage = ({ data }) => {
      if (done) return;
      if (data.error) return fail(new TypeError(data.error));
      done = true;
      resolve(new Response(data.body, { status: data.status, headers: data.headers }));
    };
    signal?.addEventListener("abort", abort, { once: true });
    try {
      signal?.throwIfAborted();
      owner.postMessage({ url: String(url), init: { ...rest, headers: [...new Headers(headers)] } }, [port2]);
    } catch (error) { fail(error); }
  });
}

/** Page side: answer provider requests from the gateway worker. */
export function servePageFetch(/** @type {MessagePort} */ port) {
  port.onmessage = ({ data, ports: [reply] }) => {
    if (!reply) return;
    const controller = new AbortController();
    reply.onmessage = () => controller.abort();
    fetch(data.url, { ...data.init, signal: controller.signal }).then(response => {
      if (response.type === "opaque") throw new TypeError("Provider response is not visible.");
      const { status, headers, body } = response;
      reply.postMessage({ status, headers: [...headers], body }, body ? [body] : []);
    }).catch(error => {
      reply.postMessage({ error: String(error?.message ?? error) });
      reply.close();
    });
  };
}
