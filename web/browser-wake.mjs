// Dispatch a browser push event with all Vis windows closed. No push service is used.
import assert from "node:assert/strict";
import { mkdtemp, readFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { openBrowser } from "./chromium.mjs";
import { createServer } from "node:http";
import { demoServer, listen, serveDemo } from "./serve.mjs";

const home = await mkdtemp(join(tmpdir(), "vis-browser-wake-"));
const portable = ["firefox","webkit"].includes(process.env.VIS_BROWSER);
const worker = portable ? await readFile(new URL("../target/web/worker.js",import.meta.url),"utf8") : "";
const server = portable ? createServer((req,res) => {
  if (req.url !== "/worker.js") return serveDemo(req,res);
  res.writeHead(200,{"content-type":"text/javascript","cache-control":"no-store"});
  // Capture the production listener in the worker. A web page cannot deliver a UA PushEvent.
  res.end(`
    const add = self.addEventListener.bind(self);
    let handle, called = [];
    self.addEventListener = (name,callback) => {
      if (name === 'push') handle = callback;
      add(name,callback);
    };
    self.registration.showNotification = async (title,options) => { called.push({title,...options}); };
    add('message', event => {
      if (event.data?.type !== 'fixture-wake') return;
      let pending;
      handle({data:{text:()=>event.data.payload},waitUntil: promise => {pending=promise;}});
      event.waitUntil(Promise.resolve(pending).then(()=>event.ports[0].postMessage(called.splice(0))));
    });
    ${worker}
  `);
}) : demoServer();
const origin = `http://127.0.0.1:${await listen(server, 0)}`;
const senderRequests = [];
const sender = createServer((request, response) => {
  senderRequests.push({ method: request.method, authorized: request.headers.authorization !== undefined });
  response.writeHead(204).end();
});
let browser;
async function until(check) {
  for (let i=0; i<100; i++) {
    const value = await check();
    if (value) return value;
    await sleep(50);
  }
  throw new Error("Chromium did not reach the wake test state.");
}
async function checkDelivery() {
  await browser.evaluate(`import('/page.js').then(m => m.start('wake-fixture',true))`);
  const result = await browser.evaluate(`(async () => {
    const request = async (path, method = 'GET') => {
      const response = await fetch(path, { method, headers: { authorization: 'Bearer wake-fixture', 'x-vis-protocol': '23' } });
      return [response.status, await response.json()];
    };
    return Promise.all([request('/v1/capabilities'), request('/v1/devices'),
      request('/v1/devices/actions/test', 'POST')]);
  })()`);
  const [[capStatus, capabilities], [deviceStatus, devices], [testStatus, refusal]] = result;
  assert.equal(capStatus, 200);
  assert.equal(deviceStatus, 200);
  assert.deepEqual(capabilities.features.push, devices.push);
  assert.equal(devices.push.web_push.is_available, false);
  assert.equal(devices.push.web_push.application_server_key, null);
  assert.equal(testStatus, 503);
  assert.equal(refusal.error.type, "push-unavailable");

  // A Push API subscription does not exempt a cross-origin send from Fetch CORS.
  const endpoint = `http://127.0.0.1:${await listen(sender, 0)}/push`;
  assert.equal(await browser.evaluate(`fetch(${JSON.stringify(endpoint)}, {
    method: 'POST', headers: { authorization: 'vapid t=fixture, k=fixture',
      'content-type': 'application/octet-stream', 'content-encoding': 'aes128gcm' }, body: 'fixture'
  }).then(() => true, () => false)`), false);
  assert.ok(senderRequests.length > 0);
  console.log(`${browser.version}: VAPID Fetch has no delivery receipt; ${JSON.stringify(senderRequests)}`);
}
async function run() {
  browser = await openBrowser(home, `${origin}/`);
  await checkDelivery();
  if (portable) {
    await browser.restartWorker();
    await browser.evaluate(`navigator.serviceWorker.register('/worker.js',{type:'module',updateViaCache:'none'})`);
    const payload = value => browser.evaluate(`navigator.serviceWorker.ready.then(registration => new Promise((resolve,reject) => {
      const port = new MessageChannel();
      port.port1.onmessage = event => resolve(event.data);
      setTimeout(()=>reject(new Error('The wake listener did not answer.')),5000);
      registration.active.postMessage({type:'fixture-wake',payload:${JSON.stringify(value)}},[port.port2]);
    }))`);
    assert.deepEqual(await payload("not a wake"),[]);
    assert.deepEqual(await payload("vis-wake"),[{tag:"vis-wake",title:"Vis",body:"Open Vis to check due work."}]);
    assert.equal(await browser.evaluate("fetch('/healthz').then(r => r.status)"),503);
    console.log(`${browser.version}: notification handler and no-owner refusal; no UA push delivery`);
    return;
  }
  await browser.call("Browser.setPermission", {permission:{name:"notifications"},setting:"granted",origin});
  let registration;
  const off = browser.observe("ServiceWorker.workerRegistrationUpdated", ({registrations}) => {
    registration = registrations.find(row => row.scopeURL === `${origin}/` && !row.isDeleted)?.registrationId ?? registration;
  });
  await browser.call("ServiceWorker.enable");
  await browser.evaluate(`import('/page.js').then(m => m.start('wake-fixture',true))`);
  await until(() => registration);
  off();
  await browser.call("Page.navigate", {url:"about:blank"});
  await until(() => browser.evaluate("location.href === 'about:blank'").catch(() => false));
  await browser.call("ServiceWorker.stopAllWorkers");
  await browser.call("ServiceWorker.deliverPushMessage", {origin,registrationId:registration,data:"vis-wake"});
  await browser.call("Page.navigate", {url:`${origin}/`});
  await until(() => browser.evaluate(`location.href === ${JSON.stringify(`${origin}/`)} && document.readyState === 'complete'`).catch(() => false));
  const notices = await until(async () => {
    const rows = await browser.evaluate(`navigator.serviceWorker.ready.then(r => r.getNotifications())
      .then(rows => rows.map(({tag,title,body})=>({tag,title,body})))`);
    return rows?.length ? rows : undefined;
  });
  assert.deepEqual(notices,[{tag:"vis-wake",title:"Vis",body:"Open Vis to check due work."}]);
  assert.equal(await browser.evaluate("fetch('/healthz').then(r=>r.status)"),503,
    "A wake event must not open the durable worker without a page owner.");
  console.log(`${browser.version}: notification from a stopped worker with no Vis tab`);
}
try {
  await run();
} finally {
  await browser?.close();
  server.close();
  sender.close();
  await rm(home,{recursive:true,force:true,maxRetries:5});
}
