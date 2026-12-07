/** @typedef {import("./pkg/vis_wasm.js").BrowserStream} BrowserStream */
/** @typedef {import("./pkg/vis_wasm.js").BrowserGateway} BrowserGateway */

// A synthetic response cannot use the network's gzip decoder. The core also
// does not need HTTP connection and framing fields from Fetch.
const hop = new Set(["connection", "keep-alive", "proxy-connection", "te",
  "trailer", "transfer-encoding", "upgrade", "proxy-authenticate", "proxy-authorization"]);

/** @param {ReadableStream<Uint8Array>} body @param {AbortSignal} signal @param {number} limit */
export async function readBody(body, signal, limit) {
  signal.throwIfAborted();
  const reader = body.getReader();
  const abort = () => { void reader.cancel(signal.reason).catch(() => {}); };
  signal.addEventListener("abort", abort, { once: true });
  const chunks = [];
  let length = 0;
  try {
    for (;;) {
      const { value, done } = await reader.read();
      signal.throwIfAborted();
      if (done) break;
      length += value.byteLength;
      if (length > limit) {
        void reader.cancel().catch(() => {});
        return undefined;
      }
      chunks.push(value);
    }
  } finally {
    signal.removeEventListener("abort", abort);
    reader.releaseLock();
  }
  const bytes = new Uint8Array(length);
  let offset = 0;
  for (const chunk of chunks) {
    bytes.set(chunk, offset);
    offset += chunk.byteLength;
  }
  return bytes;
}

/** @param {Request} request @param {number} limit */
async function readBufferedBody(request, limit) {
  request.signal.throwIfAborted();
  if (Number(request.headers.get("content-length")) > limit) return undefined;
  const bytes = await request.arrayBuffer();
  request.signal.throwIfAborted();
  return bytes.byteLength <= limit ? new Uint8Array(bytes) : undefined;
}

/** @param {BrowserStream} source @param {AbortSignal} signal @param {() => void} settle */
export function streamBody(source, signal, settle) {
  let closed = false;
  /** @type {ReadableStreamDefaultController<Uint8Array>} */
  let controller;
  const abort = () => {
    if (!closed) {
      controller.error(signal.reason);
      close();
    }
  };
  const close = () => {
    if (closed) return;
    closed = true;
    signal.removeEventListener("abort", abort);
    // Free drops the Rust stream and wakes any pending next_chunk().
    try { source.free(); } finally { settle(); }
  };
  return new ReadableStream({
    start(value) {
      controller = value;
      if (signal.aborted) abort();
      else signal.addEventListener("abort", abort, { once: true });
    },
    async pull(value) {
      try {
        const bytes = await source.next_chunk();
        if (closed) return;
        if (bytes === undefined) {
          value.close();
          close();
        } else {
          value.enqueue(bytes);
        }
      } catch (error) {
        if (!closed) value.error(error);
        close();
      }
    },
    cancel: close,
  }, { highWaterMark: 0 });
}

/** @param {BrowserGateway} gateway @param {Request} request @param {number} limit
 * @param {() => void} settle
 * @param {{next: () => Promise<Uint8Array | undefined | null>, close: () => void}} [upload] */
export async function answer(gateway, request, limit, settle, upload) {
  let streaming = false;
  try {
    const url = new URL(request.url);
    // Slicing retains a trailing '?' and the encoded path and query, as Fetch sends them.
    const target = url.href.slice(url.origin.length).split("#", 1)[0];
    const headers = [...request.headers]
      .filter(([name]) => name !== "accept-encoding" && !hop.has(name)).flat();
    const body = request.body;
    // Firefox can expose a body only through the buffered reader in a fetch event.
    const read = upload?.next ?? (body ? () => readBody(body, request.signal, limit)
      : ["GET", "HEAD"].includes(request.method) ? undefined
      : () => readBufferedBody(request, limit));
    const reply = await gateway.handle(request.method, target, headers, read, upload ? true : undefined);
    try {
      const status = reply.status;
      const responseHeaders = new Headers();
      const pairs = reply.headers();
      for (let i = 0; i < pairs.length; i += 2) {
        if (!hop.has(pairs[i])) responseHeaders.append(pairs[i], pairs[i + 1]);
      }
      const init = { status, headers: responseHeaders };
      if (request.method === "HEAD" || [204, 205, 304].includes(status)) {
        return new Response(null, init);
      }
      const source = reply.take_stream();
      if (!source) {
        // Bindgen returns an owned copy, not a view over WebAssembly memory.
        const bytes = /** @type {Uint8Array<ArrayBuffer> | undefined} */ (reply.take_bytes());
        return new Response(bytes ?? null, init);
      }
      const output = streamBody(source, request.signal, settle);
      try {
        const response = new Response(output, init);
        streaming = true;
        return response;
      } finally {
        if (!streaming) void output.cancel().catch(() => {});
      }
    } finally {
      reply.free();
    }
  } finally {
    upload?.close();
    if (!streaming) settle();
  }
}
