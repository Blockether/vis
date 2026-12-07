import { spawn } from "node:child_process";
import { once } from "node:events";
import { access } from "node:fs/promises";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { pathToFileURL } from "node:url";

const chrome = process.env.VIS_CHROMIUM ?? "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";

async function openPlaywright(home, url, name) {
  const entry = process.env.VIS_PLAYWRIGHT;
  if (!entry || !["firefox", "webkit"].includes(name)) {
    throw new Error("Set VIS_PLAYWRIGHT to the absolute playwright-core index.mjs path and VIS_BROWSER to firefox or webkit.");
  }
  const engine = (await import(pathToFileURL(entry).href))[name];
  let context, page, version;
  async function open(address) {
    context = await engine.launchPersistentContext(join(home, "profile"), {
      headless: true, serviceWorkers: "allow",
      env: { ...process.env, VIS_HOME: join(home, "vis") },
      ...(process.env.VIS_PLAYWRIGHT_EXECUTABLE ? { executablePath: process.env.VIS_PLAYWRIGHT_EXECUTABLE } : {}),
    });
    page = context.pages()[0] ?? await context.newPage();
    version = `${name}/${context.browser()?.version() ?? "persistent"}`;
    await page.goto(address, { waitUntil: "load" });
  }
  try {
    await open(url);
    const unsupported = verb => { throw new Error(`${verb} is not available in the ${name} fixture.`); };
    return {
      evaluate: async (expression, userGesture = false, timeout = 45_000) => {
        async function evaluate() {
          if (!userGesture) return page.evaluate(expression);
          await page.evaluate(source => {
            const button = document.createElement("button");
            button.id = "vis-test-gesture";
            button.textContent = "Allow test playback";
            button.onclick = () => {
              button.remove();
              globalThis.visTestGesture = Promise.resolve().then(() => (0, eval)(source));
            };
            document.body.prepend(button);
          }, expression);
          await page.locator("#vis-test-gesture").click();
          return page.evaluate(() => globalThis.visTestGesture);
        }
        const stop = new AbortController();
        try {
          return await Promise.race([evaluate(),sleep(timeout, undefined, {signal:stop.signal}).then(() => {
            throw new Error(`${name} did not answer page evaluation.`);
          })]);
        } finally {
          stop.abort();
        }
      },
      async tab(address) {
        const tab = await context.newPage();
        try { await tab.goto(address, { waitUntil: "load" }); }
        catch (error) { await tab.close(); throw error; }
        return { evaluate: expression => tab.evaluate(expression), close: () => tab.close() };
      },
      close: () => context?.close(),
      observe: verb => unsupported(verb),
      // Neither portable driver can stop a single Service Worker.
      restartWorker: async () => {
        const address = page.url();
        if (name === "firefox" && address.startsWith("http")) {
          // The Firefox driver can restore a dormant registration without control.
          // Drop the fixture registration, not its OPFS, cookies or IndexedDB.
          await page.evaluate(async () => { await (await navigator.serviceWorker.getRegistration())?.unregister(); });
        }
        await context.close();
        await open(address);
      },
      call: async (method, args = {}) => {
        switch (method) {
          case "Page.navigate": await page.goto(args.url, {waitUntil:"load"}); break;
          case "Page.reload": await page.reload({waitUntil:"load"}); break;
          case "Input.insertText": await page.keyboard.insertText(args.text); break;
          default: unsupported(method);
        }
      },
      version,
    };
  } catch (error) {
    await context?.close();
    throw error;
  }
}

// Own a private debugging pipe, not a TCP endpoint or the person's browser.
export async function openBrowser(home, url) {
  if (process.env.VIS_BROWSER) return openPlaywright(home, url, process.env.VIS_BROWSER);
  await access(chrome);
  const child = spawn(chrome, ["--headless", "--no-first-run", "--disable-background-networking",
    "--use-mock-keychain", "--password-store=basic", `--user-data-dir=${join(home, "profile")}`,
    "--remote-debugging-pipe", "about:blank"], {
    env: { ...process.env, HOME: home, VIS_HOME: join(home, "vis") },
    stdio: ["ignore", "ignore", "ignore", "pipe", "pipe"],
  });
  const closed = once(child, "close");
  const pending = new Map();
  const listeners = new Set();
  const [send, receive] = child.stdio.slice(3);
  let counter = 0;
  let text = "";
  receive.setEncoding("utf8");
  receive.on("data", chunk => {
    text += chunk;
    for (let end; (end = text.indexOf("\0")) >= 0;) {
      const message = JSON.parse(text.slice(0, end));
      text = text.slice(end + 1);
      if (message.id) pending.get(message.id)?.(message);
      else for (const listener of listeners) listener(message);
    }
  });
  send.on("error", () => {});
  function call(method, params = {}, sessionId, timeout = 15_000) {
    const id = ++counter;
    return new Promise((resolve, reject) => {
      const timer = setTimeout(() => finish({ error: `Chromium did not answer ${method}` }), timeout);
      function finish({ result, error }) {
        clearTimeout(timer);
        pending.delete(id);
        if (error) reject(new Error(error.message ?? error));
        else resolve(result);
      }
      pending.set(id, finish);
      send.write(`${JSON.stringify({ id, method, params, sessionId })}\0`);
    });
  }
  async function close() {
    await Promise.race([call("Browser.close").catch(() => {}), sleep(200)]);
    if (await Promise.race([closed.then(() => false), sleep(1500, true)])) {
      child.kill("SIGKILL");
      await closed;
    }
    for (const finish of pending.values()) finish({ error: "Chromium closed" });
  }
  try {
    const [opening, version] = await Promise.all([call("Target.createTarget", { url }), call("Browser.getVersion")]);
    async function attach(targetId) {
      const { sessionId } = await call("Target.attachToTarget", { targetId, flatten: true });
      return sessionId;
    }
    const sessionId = await attach(opening.targetId);
    const childTargets = new Map();
    const remember = event => {
      if (event.sessionId !== sessionId) return;
      if (event.method === "Target.attachedToTarget") {
        childTargets.set(event.params.sessionId, event.params.targetInfo);
      } else if (event.method === "Target.detachedFromTarget") childTargets.delete(event.params.sessionId);
    };
    listeners.add(remember);
    await call("Target.setAutoAttach", {autoAttach: true, waitForDebuggerOnStart: false,
      flatten: true, filter: [{type: "worker"}]}, sessionId);
    async function evaluate(expression, userGesture = false, timeout = 45_000, session = sessionId) {
      const { result, exceptionDetails } = await call("Runtime.evaluate", {
        expression, userGesture, awaitPromise: true, returnByValue: true,
      }, session, timeout);
      if (exceptionDetails) throw new Error(result.description ?? exceptionDetails.text);
      return result.value;
    }
    async function tab(url) {
      const { targetId } = await call("Target.createTarget", { url });
      const stop = () => call("Target.closeTarget", { targetId });
      try {
        const session = await attach(targetId);
        const read = expression => evaluate(expression, false, 45_000, session);
        for (let step = 0; step < 100; step++) {
          if (await read(`location.href === ${JSON.stringify(url)} && document.readyState === 'complete'`)) {
            return { evaluate: read, close: stop };
          }
          await sleep(50);
        }
        throw new Error("Chromium did not load the second tab.");
      } catch (error) { await stop(); throw error; }
    }
    // Sample the active test page and its workers, not the browser process RSS.
    async function memory() {
      const {targetInfos} = await call("Target.getTargets");
      const targets = targetInfos.filter(target => target.targetId === opening.targetId ||
        (["worker", "shared_worker", "service_worker"].includes(target.type) && target.url.startsWith(new URL(url).origin + "/")));
      async function sample(target, linked) {
        const attached = linked === undefined && target.targetId !== opening.targetId;
        const session = linked ?? (attached ? await attach(target.targetId) : sessionId);
        const request = (method, params) => call(method, params, session);
        try {
          const {usedSize} = await request("Runtime.getHeapUsage");
          const {result} = await request("Runtime.evaluate", {expression: "WebAssembly.Memory.prototype", objectGroup: "vis-soak"});
          const {objects} = await request("Runtime.queryObjects", {prototypeObjectId: result.objectId, objectGroup: "vis-soak"});
          const bytes = await request("Runtime.callFunctionOn", {objectId: objects.objectId, returnByValue: true,
            functionDeclaration: "function () { return this.reduce((sum, memory) => sum + memory.buffer.byteLength, 0); }"});
          if (bytes.exceptionDetails) throw new Error("Could not sample Wasm memory.");
          return {target: target.type, script: new URL(target.url).pathname, jsHeapBytes: usedSize, wasmBytes: bytes.result.value};
        } finally {
          await request("Runtime.releaseObjectGroup", {objectGroup: "vis-soak"});
          if (attached) await call("Target.detachFromTarget", {sessionId: session});
        }
      }
      const samples = [];
      const seen = new Set();
      for (const [session, target] of childTargets) {
        if (target.url.startsWith(new URL(url).origin + "/")) {
          samples.push(await sample(target, session));
          seen.add(target.targetId);
        }
      }
      for (const target of targets) if (!seen.has(target.targetId)) samples.push(await sample(target));
      return samples;
    }
    function observe(method, callback) {
      const listener = event => {
        if (event.method === method && event.sessionId === sessionId) callback(event.params);
      };
      listeners.add(listener);
      return () => listeners.delete(listener);
    }
    for (let step = 0; step < 100; step++) {
      if (await evaluate(`location.href === ${JSON.stringify(url)} && document.readyState === 'complete'`)) {
        await call("ServiceWorker.enable", {}, sessionId);
        return { evaluate, close, observe, tab, memory, call: (method, params) => call(method, params, sessionId), version: version.product,
          restartRouter: () => call("ServiceWorker.stopAllWorkers", {}, sessionId),
          restartWorker: async () => {
            await evaluate("import('/page.js').then(page => page.stop())");
            await call("ServiceWorker.stopAllWorkers", {}, sessionId);
          } };
      }
      await sleep(50);
    }
    throw new Error("Chromium did not load the demo page");
  } catch (error) {
    await close();
    throw error;
  }
}
