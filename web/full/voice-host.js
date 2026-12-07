// Called only for a message from the authenticated gateway's current window.
export async function attachVoice(worker, core, source, port, { session, voice, ticket }, current) {
  const refuse = () => { port.postMessage({ refused: true }); port.close(); };
  if (![session, voice, ticket].every(value => typeof value === "string" && value.length <= 80)) return refuse();
  if (source.id !== current()) return refuse();
  let end;
  const done = new Promise(resolve => { end = resolve; });
  let deadline = Date.now() + 15_000;
  let inFlight = 0;
  let active = true;
  let stopping;
  const send = (text, bytes) => {
    if (!active) return;
    const event = JSON.parse(text);
    if (event.type === "output.interrupted") stopping = event.output_epoch;
    port.postMessage({ event, bytes }, bytes instanceof Uint8Array ? [bytes.buffer] : []);
    if (event.type === "session.closed") end();
  };
  if (!core.voice_attach?.(session, voice, ticket, send)) return refuse();
  const timer = setInterval(async () => {
    if (Date.now() >= deadline || source.id !== current() || !await worker.clients.get(source.id)) end();
  }, 2_000);
  port.onmessageerror = end;
  port.onmessage = ({ data }) => {
    if (!active || source.id !== current()) return end();
    const binary = data instanceof ArrayBuffer;
    if (inFlight >= 32 || (binary ? data.byteLength > 972 : typeof data !== "string" || data.length > 8192)) return end();
    if (!binary && data.startsWith("stopped:")) {
      if (stopping !== undefined && data === `stopped:${stopping}`) {
        port.postMessage({ event: { type: "output.interrupted", output_epoch: stopping, abort: "acknowledged" } });
        stopping = undefined;
      }
      return;
    }
    const heartbeat = data === '{"type":"heartbeat"}';
    if (heartbeat) deadline = Date.now() + 15_000;
    inFlight++;
    // Start the reducer in receive order. A model call does not hold a later stop control.
    void core.voice_input(session, voice, binary ? "" : data, binary ? new Uint8Array(data) : new Uint8Array())
      .then(() => {
        if (!active) return;
        if (binary) port.postMessage({ credit: true });
        if (heartbeat) port.postMessage({ heartbeat: true });
      }, end)
      .finally(() => { inFlight--; });
  };
  try { await done; }
  finally {
    core.voice_disconnect(session, voice);
    active = false;
    clearInterval(timer);
    port.close();
  }
}
