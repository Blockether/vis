import { remoteResponse } from "./route.js";

const leases = new Map();
  self.addEventListener("activate", event => event.waitUntil(self.clients.claim()));
  self.addEventListener("push", event => {
    // Wake is a notification, not authority to execute a turn or open local data.
    if (event.data?.text() !== "vis-wake") return;
    event.waitUntil(self.registration.showNotification("Vis", {
      body: "Open Vis to check due work.", tag: "vis-wake",
    }));
  });
  self.addEventListener("notificationclick", event => {
    if (event.notification.tag !== "vis-wake") return;
    event.notification.close();
    // Never open a URL from a push payload.
    const scope = self.registration.scope;
    event.waitUntil(self.clients.matchAll({ type: "window" }).then(windows =>
      windows.find(window => window.url === scope)?.focus() ?? self.clients.openWindow(scope)));
  });
self.addEventListener("message", event => {
  const {source, data} = event;
  if (source?.type !== "window" || new URL(source.url).origin !== location.origin) return;
  if (data?.type === "vis-claim") event.waitUntil(self.clients.claim());
  if (data?.type === "vis-activate") event.waitUntil(self.skipWaiting());
  if (data?.type === "vis-pulse") {
    for (const port of leases.get(source.id) ?? []) port.postMessage({pulse: true});
  }
});

let owner;
async function connect(event, window) {
  const channel = new MessageChannel();
  const port = channel.port1;
  const ready = await new Promise(resolve => {
    const timer = setTimeout(() => resolve(false), 500);
    port.onmessage = ({data}) => { clearTimeout(timer); resolve(data?.ready === true); };
    try {
      window.postMessage({type:"vis-route", samePage: window.id === event.clientId}, [channel.port2]);
    } catch { clearTimeout(timer); resolve(false); }
  });
  if (!ready) port.close();
  return ready ? port : undefined;
}

async function route(event, end) {
  try {
    const windows = await self.clients.matchAll({type:"window"});
    // Ask the last owner first. Requests and their authority go only to the owner.
    windows.sort((a, b) => Number(b.id === owner) - Number(a.id === owner));
    for (const window of windows) {
      const port = await connect(event, window);
      if (!port) continue;
      owner = window.id;
      const set = leases.get(owner) ?? new Set();
      leases.set(owner, set);
      set.add(port);
      return await remoteResponse(port, event.request, () => {
        set.delete(port);
        if (!set.size) leases.delete(window.id);
        end();
      });
    }
  } catch { /* Do not retry a request after it was sent. */ }
  end();
  return new Response("Open the demo page to start the browser gateway.\n", {status:503});
}

self.addEventListener("fetch", event => {
  const {origin, pathname} = new URL(event.request.url);
  if (origin !== location.origin || !(pathname.startsWith("/v1/") || pathname.startsWith("/docs/")
      || ["/healthz", "/readyz", "/openapi.json", "/docs", "/metrics"].includes(pathname))) return;
  let end;
  event.waitUntil(new Promise(resolve => { end = resolve; }));
  event.respondWith(route(event, end));
});
