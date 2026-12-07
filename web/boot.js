import init, { BrowserConfig, BrowserGateway, body_limit } from "./pkg/vis_wasm.js";
import { boot, routes } from "./pkg/boot-assets.js";

export { BrowserConfig, body_limit };

function needsRoutes(method, target) {
  if (method === "OPTIONS") return false;
  if (method !== "GET") return true;
  const path = target.split("?", 1)[0];
  return !["/healthz", "/readyz", "/v1/events"].includes(path);
}

async function instantiate(url, imports) {
  const response = await fetch(url, { signal: AbortSignal.timeout(15000), redirect: "error" });
  if (!response.ok) throw new Error("Gateway routes are not available.");
  return WebAssembly.instantiateStreaming(response, imports);
}

// Load routes without replacing boot state.
export async function openBoot({ primary, secondary = instantiate } = {}) {
  const exports = await init({ module_or_path: primary ?? new URL(`./pkg/${boot}`, import.meta.url) });
  let pending;
  function loadRoutes() {
    if (!pending) {
      pending = secondary(new URL(`./pkg/${routes}`, import.meta.url), { __vis_primary: exports })
        .catch(error => { pending = undefined; throw error; });
    }
    return pending;
  }
  return (config, store) => {
    const core = new BrowserGateway(config, store);
    return {
      free: () => core.free(),
      automation_tick: () => core.automation_tick(),
      async handle(method, target, headers, body, chunked) {
        if (needsRoutes(method, target)) await loadRoutes();
        return core.handle(method, target, headers, body, chunked);
      },
    };
  };
}
