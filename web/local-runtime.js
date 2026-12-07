// Use only an approved entry. This helper does not isolate a worker from its origin.
export function localRuntime(entry, deadlineMs = 300_000) {
  const url = new URL(entry, location.href);
  if (url.origin !== location.origin || url.username || url.password || url.search || url.hash ||
      !["http:", "https:"].includes(url.protocol) || !Number.isInteger(deadlineMs) ||
      deadlineMs < 1 || deadlineMs > 300_000) throw new Error("Runtime unavailable.");
  const { port1: port, port2: control } = new MessageChannel();
  const leases = new Set();
  function close() {
    for (const stop of leases) stop();
    control.close();
    port.close();
    removeEventListener("pagehide", close);
  }
  addEventListener("pagehide", close);
  control.onmessage = ({ data, ports: [protocol, lifetime, extra] }) => {
    if (data?.type !== "vis-runtime-open" || data.protocol !== "vis-runtime/1" ||
        !protocol || !lifetime || extra || leases.size >= 16) {
      lifetime?.postMessage(null);
      protocol?.close();
      lifetime?.close();
      extra?.close();
      return;
    }
    let worker;
    const timer = setTimeout(stop, deadlineMs);
    function stop() {
      if (!leases.delete(stop)) return;
      clearTimeout(timer);
      worker?.terminate();
      lifetime.postMessage(null);
      lifetime.close();
    }
    leases.add(stop);
    lifetime.onmessage = lifetime.onmessageerror = stop;
    try {
      worker = new Worker(url, { type: "module" });
      worker.onerror = worker.onmessageerror = stop;
      worker.postMessage({type:"vis-runtime-open",protocol:"vis-runtime/1"}, [protocol]);
    } catch {
      protocol.close();
      stop();
    }
  };
  return { port, close };
}
