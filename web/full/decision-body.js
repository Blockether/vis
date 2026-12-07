import pin from "./inference/gliner-pin.js";

// A reader can send one chunk at a time. Only the exact full edition upload
// route uses this limit. Do not start reading until Rust passes admission.
export function decisionBody(request) {
  const signal = AbortSignal.any([request.signal, AbortSignal.timeout(120_000)]);
  let reader, chunk, read = 0;
  const abort = () => { void reader?.cancel(signal.reason).catch(() => {}); };
  return {
    async next() {
      signal.throwIfAborted();
      if (!reader) {
        const coding = request.headers.get("content-encoding");
        if (coding && coding.trim().toLowerCase() !== "identity") throw new Error("Use an unencoded ZIP.");
        if (Number(request.headers.get("content-length")) > pin.bytes) return undefined;
        let body = request.body;
        if (!body) {
          // Firefox may hide the fetch-event Request stream. Keep this large
          // body in the user agent Blob, not a byte array in JavaScript or Wasm.
          const blob = await request.blob();
          if (blob.size > pin.bytes) return undefined;
          body = blob.stream();
        }
        signal.throwIfAborted();
        reader = body.getReader();
        signal.addEventListener("abort", abort, { once: true });
      }
      while (!chunk?.length) {
        const { done, value } = await reader.read();
        signal.throwIfAborted();
        if (done) return null;
        if (value.length > pin.bytes - read) return undefined;
        read += value.length;
        chunk = value;
      }
      const part = chunk.subarray(0, 1024 * 1024);
      chunk = chunk.subarray(part.length);
      return part;
    },
    close() {
      signal.removeEventListener("abort", abort);
      if (reader) {
        void reader.cancel().catch(() => {});
        reader.releaseLock();
      }
      chunk = undefined;
    },
  };
}
