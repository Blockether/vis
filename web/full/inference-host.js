export function inference() {
  let port;
  let serial = 0;
  const pending = new Map();
  const responses = new Map();
  const unavailable = () => new Error("The inference Worker is not available.");
  return {
    attach(next) {
      port?.postMessage({ close: true });
      port?.close();
      for (const reject of pending.values()) reject(unavailable());
      pending.clear();
      port = next;
      if (port) port.onmessage = ({ data: { id, output } }) => responses.get(id)?.(output);
    },
    async call(op, args, bytes) {
      if (!port || pending.size >= 128) throw unavailable();
      const id = ++serial;
      return new Promise((resolve, reject) => {
        function finish(value, error) {
          pending.delete(id);
          clearTimeout(timer);
          if (error || value === undefined) reject(error ?? unavailable());
          else resolve(value);
        }
        const short = op === "decision-begin" || op === "decision-part" || op === "decision-discard";
        const timer = setTimeout(() => finish(undefined), short ? 10_000 : 180_000);
        pending.set(id, error => finish(undefined, error));
        responses.set(id, finish);
        try { port.postMessage({ id, op, args, bytes }, bytes instanceof Uint8Array ? [bytes.buffer] : []); }
        catch (error) { finish(undefined, error); }
      }).finally(() => responses.delete(id));
    },
  };
}
