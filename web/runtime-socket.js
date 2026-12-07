const SIZE = 1 << 20;
const PROTOCOL = "vis-runtime.v1";
const WIRE = "vis-runtime/1";
const CLOSE = () => new Error("Runtime unavailable.");
const utf8 = new TextEncoder();
const fits = text => typeof text === "string" && text.length <= SIZE && utf8.encode(text).length <= SIZE;

// A runtime is selected by the page, not by the model or the runtime itself.
export function runtimeLease(address) {
  const url = new URL(address);
  const loopback = ["localhost", "127.0.0.1", "[::1]"].includes(url.hostname);
  if ((url.protocol !== "wss:" && !(url.protocol === "ws:" && loopback)) ||
      url.username || url.password || url.search || url.hash) throw CLOSE();
  return () => {
    const socket = new WebSocket(url, PROTOCOL);
    const lease = frames(text => socket.send(text), () => {
      if (socket.readyState < WebSocket.CLOSING) socket.close();
    });
    socket.onclose = socket.onerror = lease.close;
    socket.onopen = () => socket.protocol === PROTOCOL ? lease.open() : lease.close();
    socket.onmessage = ({ data }) => lease.message(data);
    return [lease.request, lease.close];
  };
}

// The launcher owns one module Worker and a lifetime port for each activation.
export function runtimeWorkerLease(control, packaged = false) {
  return () => {
    const { port1: lifetime, port2: stop } = new MessageChannel();
    let port;
    const lease = frames(text => port.postMessage(text), () => {
      try { port?.postMessage(null); } finally {
        port?.close();
        try { lifetime.postMessage(null); } finally { lifetime.close(); }
      }
    }, true, packaged ? 300_000 : 60_000);
    function attach(channel) {
      port = channel;
      port.onmessageerror = lease.close;
      port.onmessage = ({ data }) => lease.message(data);
      lease.open();
    }
    lifetime.onmessageerror = lease.close;
    lifetime.onmessage = ({ data, ports: [channel, extra] }) => {
      if (packaged && data === true && channel && !port && !extra) attach(channel);
      else { channel?.close(); extra?.close(); lease.close(); }
    };
    const message = { type:"vis-runtime-open", protocol:WIRE };
    if (packaged) {
      try { control.postMessage(message, [stop]); }
      catch { stop.close(); lease.close(); }
    } else {
      const { port1, port2 } = new MessageChannel();
      attach(port1);
      try { control.postMessage(message, [port2, stop]); }
      catch { port2.close(); stop.close(); lease.close(); }
    }
    return [lease.request, lease.close, lease.isOpen];
  };
}

// Both carriers use the same frame and host-call limits.
function frames(send, disconnect, cancelEval = false, evalDeadline = 60_000) {
  let receive, closed = false, didOpen, failOpen;
  const ready = new Promise((resolve, reject) => { didOpen = resolve; failOpen = reject; });
  void ready.catch(() => {}); // The carrier can close before its first request.
  const connectTimer = setTimeout(close, 5000);
  function open() {
    clearTimeout(connectTimer);
    didOpen();
  }
  function close() {
    if (closed) return;
    closed = true;
    clearTimeout(connectTimer);
    failOpen(CLOSE());
    const pending = receive;
    if (cancelEval && pending?.block !== undefined) {
      // The next ID is unused. Disconnect also stops a worker that cannot read cancel.
      try { send(JSON.stringify({id:pending.id + 1,op:"cancel",call:pending.block}) + "\n"); }
      catch { /* The peer has already closed. */ }
    }
    pending?.fail(CLOSE());
    try { disconnect(); } catch { /* The peer has already closed. */ }
  }
  function message(data) {
    if (!receive || !fits(data)) { close(); return; }
    try {
      const frame = JSON.parse(data);
      if (frame.event === "output") {
        const slot = receive;
        if (slot.block === undefined || frame.block !== slot.block ||
            !["stdout", "stderr"].includes(frame.stream) || typeof frame.data !== "string" ||
            Object.keys(frame).length !== 4 || ++slot.events > 64 ||
            (slot.eventBytes += utf8.encode(frame.data).length) > (256 << 10)) close();
        // The terminal eval reply owns the saved output.
        return;
      }
      if (frame.op === "host_call") {
        const slot = receive;
        if (!slot.host || slot.hostPending || ++slot.hostCalls > 8) { close(); return; }
        slot.hostPending = true;
        void Promise.resolve(slot.host(data, slot.stopped)).then(reply => {
          if (receive !== slot) return;
          if (!fits(reply)) { close(); return; }
          slot.hostPending = false;
          send(reply);
        }).catch(() => { if (receive === slot) close(); });
        return;
      }
      if (receive.hostPending) { close(); return; }
    } catch { close(); return; }
    receive.accept(data);
  }
  async function request(text, host) {
    await ready;
    if (closed || receive || !fits(text)) throw CLOSE();
    const frame = JSON.parse(text);
    const block = frame.op === "eval" ? frame.block : undefined;
    return new Promise((resolve, reject) => {
      let stop;
      const stopped = new Promise(resolve => { stop = resolve; });
      const finish = callback => value => {
        receive = undefined; clearTimeout(timer); stop(); callback(value);
      };
      // Use the native eval limit for a reviewed package. Other frames stay short.
      const timer = setTimeout(close, block === undefined ? 60_000 : evalDeadline);
      receive = { accept:finish(resolve), fail:finish(reject), host, hostCalls:0, hostPending:false, stopped,
        id:frame.id, block, events:0, eventBytes:0 };
      try { send(text); } catch { close(); }
    });
  }
  return { open, close, message, request, isOpen: () => !closed };
}
