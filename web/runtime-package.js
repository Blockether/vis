// This asset is loaded only when the page reviews or starts a package.
const MANIFEST = "vis-runtime.json";
const MAX_PACKAGE = 128 << 20;
const MAX_FILE = 64 << 20;
const MAX_ENTRY = 8 << 20;
const MAX_MANIFEST = 256 << 10;
const BLOCK = 512;
const ascii = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });
const utf8 = new TextEncoder();
const hashText = /^[0-9a-f]{64}$(?![\s\S])/;
const pathText = /^[A-Za-z0-9._-]+(?:\/[A-Za-z0-9._-]+)*$(?![\s\S])/;

export class RuntimePackageError extends Error {
  constructor(code, message, feature) {
    super(message);
    this.name = "RuntimePackageError";
    this.code = code;
    if (feature) this.feature = feature;
  }
}

const invalid = message => new RuntimePackageError("invalid-runtime-package", message);
const unavailable = feature => new RuntimePackageError("runtime-unavailable",
  `This host cannot provide runtime ${feature}.`, feature);
const digest = value => crypto.subtle.digest("SHA-256", value);
const hex = buffer => Array.from(new Uint8Array(buffer), n => n.toString(16).padStart(2, "0")).join("");
const zeros = bytes => bytes.every(n => n === 0);

function field(bytes) {
  const end = bytes.indexOf(0);
  if (end < 0) return ascii.decode(bytes);
  if (!zeros(bytes.subarray(end))) throw invalid("Invalid archive header.");
  return ascii.decode(bytes.subarray(0, end));
}

function octal(bytes) {
  const value = ascii.decode(bytes);
  if (!/^ *[0-7]+[\0 ]*$(?![\s\S])/.test(value)) throw invalid("Invalid archive number.");
  return Number.parseInt(value, 8);
}

// Read a file-only USTAR archive without expanding or extracting it.
function archiveFiles(bytes) {
  const files = new Map(), folded = new Set();
  for (let at = 0; at + 2 * BLOCK <= bytes.length;) {
    const header = bytes.subarray(at, at + BLOCK);
    if (zeros(header)) {
      if (!zeros(bytes.subarray(at))) break;
      for (const key of folded) {
        for (let slash = key.indexOf("/"); slash >= 0; slash = key.indexOf("/", slash + 1)) {
          if (folded.has(key.slice(0, slash))) throw invalid("A package file is also used as a directory.");
        }
      }
      return files;
    }
    if (field(header.subarray(257, 263)) !== "ustar" || field(header.subarray(263, 265)) !== "00" ||
        ![0, 48].includes(header[156]) || !zeros(header.subarray(157, 257))) {
      throw invalid("Use regular files only in a USTAR archive.");
    }
    const sum = header.reduce((total, byte, i) => total + (i >= 148 && i < 156 ? 32 : byte), 0);
    if (sum !== octal(header.subarray(148, 156))) throw invalid("Invalid archive header checksum.");
    const prefix = field(header.subarray(345, 500));
    const name = field(header.subarray(0, 100));
    const key = prefix ? `${prefix}/${name}` : name;
    if (!pathText.test(key) || key.split("/").some(part => part === "." || part === "..") ||
        folded.has(key.toLowerCase()) || files.size === 2049) {
      throw invalid("Invalid or repeated package path.");
    }
    const length = octal(header.subarray(124, 136));
    const start = at + BLOCK;
    at = start + Math.ceil(length / BLOCK) * BLOCK;
    if (length > (key === MANIFEST ? MAX_MANIFEST : MAX_FILE) || at + 2 * BLOCK > bytes.length ||
        !zeros(bytes.subarray(start + length, at))) throw invalid("Invalid archive file size or padding.");
    folded.add(key.toLowerCase());
    files.set(key, bytes.subarray(start, start + length));
  }
  throw invalid("The archive has no valid end marker.");
}

async function verify(archive, approval) {
  if (!(archive instanceof Blob) || archive.size > MAX_PACKAGE || archive.size % BLOCK || archive.size < 3 * BLOCK) {
    throw invalid("Use a file-only USTAR archive of at most 128 MiB.");
  }
  if (!globalThis.crypto?.subtle) throw unavailable("secure-context");
  const bytes = new Uint8Array(await archive.arrayBuffer());
  const packageDigest = hex(await digest(bytes));
  if (approval !== undefined && approval !== packageDigest) {
    throw new RuntimePackageError("runtime-package-unapproved", "The archive does not match the approved digest.");
  }
  let files;
  try { files = archiveFiles(bytes); }
  catch (error) {
    if (error instanceof RuntimePackageError) throw error;
    throw invalid("Invalid archive header.");
  }
  const manifest = files.get(MANIFEST);
  if (!manifest) throw invalid("The archive does not have vis-runtime.json.");
  const { default: init, browser_runtime_manifest: parse } = await import("./turns/vis_wasm.js");
  await init();
  let descriptor;
  try { descriptor = JSON.parse(parse(manifest)); }
  catch { throw invalid("Invalid browser runtime descriptor."); }
  const { launch, assets } = descriptor.browser;
  if (Object.hasOwn(assets, MANIFEST) || files.size !== Object.keys(assets).length + 1) {
    throw invalid("The archive does not match the asset table.");
  }
  for (const { entry } of Object.values(launch)) {
    const file = files.get(entry);
    if (!file?.length || file.length > MAX_ENTRY) throw invalid("Invalid browser entry size.");
  }
  for (const [key, sha256] of Object.entries(assets)) {
    const file = files.get(key);
    if (!file || hex(await digest(file)) !== sha256) throw invalid(`The asset does not match its digest: ${key}`);
  }
  files.delete(MANIFEST);
  return { descriptor, digest: packageDigest, manifest, files };
}

/** Review the descriptor and exact archive digest. This does not start package code. */
export async function inspectRuntimePackage(archive) {
  const { descriptor, digest } = await verify(archive);
  return { descriptor, digest };
}

/** Open the approved session profile. The caller owns the returned lease control. */
export async function launchRuntimePackage(archive, approvedDigest, { role = "session", deadlineMs = 300_000 } = {}) {
  if (typeof approvedDigest !== "string" || !hashText.test(approvedDigest)) {
    throw new RuntimePackageError("runtime-package-unapproved", "Approve the exact archive digest before launch.");
  }
  if (!Number.isInteger(deadlineMs) || deadlineMs < 1 || deadlineMs > 300_000) throw unavailable("deadline");
  const { descriptor, digest: sha256, manifest, files } = await verify(archive, approvedDigest);
  if (role !== "session" || !descriptor.browser.launch.session) throw unavailable(role);
  if (!Object.hasOwn(descriptor.session.state, "ephemeral")) throw unavailable("persistent-state");
  for (const feature of descriptor.browser.requires) {
    if (!["module-worker", "sandbox", "wasm-jspi"].includes(feature)) throw unavailable(feature);
  }
  const entry = descriptor.browser.launch.session.entry;
  const hasJspi = descriptor.browser.requires.includes("wasm-jspi");
  const control = await openSandbox(files, entry, hasJspi, deadlineMs);
  return { ...control, runtime: { package: { manifest: manifest.slice().buffer, digest: sha256 } } };
}

async function openSandbox(files, entry, hasJspi, deadlineMs) {
  const frame = document.createElement("iframe");
  if (!("srcdoc" in frame) || !("sandbox" in frame)) throw unavailable("sandbox");
  // The trusted bootstrap is independent of every byte in the package.
  const script = runtimeSandboxSource();
  const hash = btoa(String.fromCharCode(...new Uint8Array(await digest(utf8.encode(script)))));
  frame.sandbox = "allow-scripts";
  frame.hidden = true;
  frame.referrerPolicy = "no-referrer";
  frame.srcdoc = `<!doctype html><meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'sha256-${hash}' 'wasm-unsafe-eval'; worker-src data:; connect-src 'none'; base-uri 'none'; form-action 'none'"><script>${script}</script>`;
  const { port1: port, port2: inside } = new MessageChannel();
  const { port1: boot, port2: ready } = new MessageChannel();
  let timer, closed = false, running = false;
  function remove() {
    clearTimeout(timer);
    frame.remove();
    boot.close();
  }
  function close() {
    if (closed) return;
    closed = true;
    clearTimeout(timer);
    port.close();
    removeEventListener("pagehide", close);
    if (!running) { remove(); return; }
    boot.onmessage = remove;
    timer = setTimeout(remove, 500);
    boot.postMessage(null);
  }
  addEventListener("pagehide", close);
  try {
    await new Promise((resolve, reject) => {
      timer = setTimeout(() => reject(unavailable("sandbox")), 5_000);
      boot.onmessage = ({ data }) => {
        if (data === true) { running = true; resolve(); }
        else reject(unavailable(["sandbox", "module-worker", "wasm-jspi"].includes(data) ? data : "sandbox"));
      };
      frame.onload = () => {
        frame.onload = null;
        frame.contentWindow.postMessage({ entry, files, hasJspi, deadlineMs }, "*", [inside, ready]);
      };
      document.body.append(frame);
    });
  } catch (error) { close(); throw error; }
  clearTimeout(timer);
  return { port, close };
}

// The host can allow this exact bootstrap with a CSP hash.
export function runtimeSandboxSource() { return `(${sandboxMain.toString()})()`; }

// This function runs only in the credential-free, opaque document.
function sandboxMain() {
  addEventListener("message", async ({ source, data, ports: [control, ready] }) => {
    if (source !== parent || !control || !ready) return;
    if (self.origin !== "null") { ready.postMessage("sandbox"); return; }
    const { entry, files, hasJspi, deadlineMs } = data;
    // A data module stays opaque in browsers that cannot load blob:null as a module.
    // Lock storage and child workers before evaluation. Some engines expose cache
    // storage even in an opaque worker. CSP also denies network and module imports.
    const guard = `(${lockWorker.toString()})();\n`;
    function lockWorker() {
      const scope = globalThis;
      if (typeof scope !== "object" || scope === null) throw "Invalid worker scope";
      const { defineProperty, getPrototypeOf, hasOwn } = scope.Object;
      const denied = { value: undefined, configurable: false, writable: false };
      function lock(target, key) {
        for (let owner = target; owner; owner = getPrototypeOf(owner)) {
          if (hasOwn(owner, key)) defineProperty(owner, key, denied);
        }
        defineProperty(target, key, denied);
      }
      for (const key of ["Worker", "SharedWorker", "caches", "indexedDB", "cookieStore", "localStorage", "sessionStorage"]) {
        lock(scope, key);
      }
      for (const key of ["storage", "storageBuckets"]) lock(scope.navigator, key);
    }
    function moduleUrl(bytes) {
      return new Promise((resolve, reject) => {
        const reader = new FileReader();
        reader.onload = () => resolve(reader.result);
        reader.onerror = reject;
        reader.readAsDataURL(new Blob([guard, bytes], {type:"text/javascript"}));
      });
    }
    let probe;
    try {
      const url = await moduleUrl("postMessage([self.origin, typeof WebAssembly.Suspending, typeof WebAssembly.promising])");
      probe = new Worker(url, {type:"module"});
    } catch { ready.postMessage("module-worker"); return; }
    const stopProbe = () => probe.terminate();
    probe.onerror = () => { stopProbe(); ready.postMessage("module-worker"); };
    probe.onmessage = ({ data: [origin, suspend, promise] }) => {
      stopProbe();
      if (origin !== "null") { ready.postMessage("sandbox"); return; }
      if (hasJspi && (suspend !== "function" || promise !== "function")) { ready.postMessage("wasm-jspi"); return; }
      control.onmessage = open;
      ready.onmessage = ready.onmessageerror = () => {
        control.close();
        for (const stop of leases) stop();
        ready.postMessage(null);
        ready.close();
      };
      ready.postMessage(true);
    };
    // Limit memory as well as time. The frame holds one copy of the archive.
    const leases = new Set();
    async function open({ data, ports: [lifetime, ...extra] }) {
      if (data?.type !== "vis-runtime-open" || data.protocol !== "vis-runtime/1" || !lifetime || extra.length || leases.size >= 4) {
        lifetime?.postMessage(null);
        lifetime?.close();
        for (const port of extra) port.close();
        return;
      }
      const { port1: peer, port2: port } = new MessageChannel();
      let worker;
      const timer = setTimeout(stop, deadlineMs);
      leases.add(stop);
      function stop() {
        if (!leases.delete(stop)) return;
        clearTimeout(timer);
        worker?.terminate();
        peer.close();
        lifetime.postMessage(null);
        lifetime.close();
      }
      lifetime.onmessage = lifetime.onmessageerror = stop;
      try {
        const module = await moduleUrl(files.get(entry));
        if (!leases.has(stop)) { port.close(); return; }
        worker = new Worker(module, {type:"module"});
        worker.onerror = worker.onmessageerror = stop;
        // Queue verified bytes before handing the peer port to the gateway.
        const assets = Object.create(null);
        for (const [key, bytes] of files) if (key !== entry) assets[key] = bytes.slice().buffer;
        peer.postMessage({ assets }, Object.values(assets));
        worker.postMessage({type:"vis-runtime-open", protocol:"vis-runtime/1"}, [port]);
        lifetime.postMessage(true, [peer]);
      } catch { port.close(); stop(); }
    }
  }, { once: true });
}
