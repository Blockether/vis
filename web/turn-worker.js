import init, { BrowserConfig, BrowserGateway, body_limit } from "./turns/vis_wasm.js";
import { configFor } from "./config.js";
import { registerGateway } from "./worker-host.js";
import { runtimeLease, runtimeWorkerLease } from "./runtime-socket.js";
import { brokerCall, fetchLease } from "./provider-fetch.js";

const asset = /* TURN_WASM_PIN */ null;

async function promptAsset(filename, limit) {
  const response = await fetch(new URL(`./tokenizer/${filename}`, import.meta.url),
    {credentials:"omit",redirect:"error",signal:AbortSignal.timeout(6000)});
  if (!response.ok || !response.body) throw new Error("Prompt asset unavailable.");
  const reader = response.body.getReader();
  const bytes = new Uint8Array(limit);
  let length = 0;
  try {
    for (;;) {
      const { value, done } = await reader.read();
      if (done) return bytes.subarray(0,length);
      if (value.length > limit - length) throw new Error("Prompt asset too large.");
      bytes.set(value,length);
      length += value.length;
    }
  } finally { await reader.cancel().catch(() => {}); }
}

registerGateway(async ({ token, provider }, store, loadOpenApi, holdTurn, runtimePort, loadManual) => {
  if (!store || !provider) throw new Error("The turn worker needs a store and provider.");
  await init({ module_or_path: fetch(new URL(`./turns/${asset.url}`, import.meta.url), {
    integrity: asset.integrity, redirect: "error", signal: AbortSignal.timeout(15000),
  }) });
  const config = configFor(token, location, BrowserConfig);
  config.set_openapi_loader(loadOpenApi);
  config.set_manual_loader(loadManual);
  config.set_turn_lifetime(holdTurn);
  config.set_prompt_tokenizer(() => Promise.all([
    promptAsset("o200k_base.tiktoken", 4_000_000), promptAsset("categories.txt", 32_768),
  ]));
  if (provider.runtime) {
    const { tool, url, council, language, package: reviewed } = provider.runtime;
    if (reviewed) {
      if (!runtimePort || url) throw new Error("Use an approved runtime package lease.");
      config.set_runtime_package(new Uint8Array(reviewed.manifest), reviewed.digest, runtimeWorkerLease(runtimePort, true));
    } else {
      const open = runtimePort ? runtimeWorkerLease(runtimePort) : url ? runtimeLease(url) : undefined;
      config.set_runtime_tool(JSON.stringify(tool), open, language);
      if (council === true) config.enable_runtime_council();
      if (typeof provider.runtime.workspace === "string") config.set_remote_workspace(brokerCall(provider.runtime.workspace));
    }
  }
  if (provider.relay) config.set_provider_relay(provider.relay);
  const { id, endpoint, model, style, project, key, extensions, metadata, pricing, inputLimit, resumeScope } = provider;
  config.set_provider(JSON.stringify({ id, endpoint, model, style, project, extensions, metadata, pricing, input_limit:inputLimit, resume_scope:resumeScope }),
    provider.relay ? "" : key ?? "", (target, relay) => {
      const url = new URL(target);
      // Direct BYOK is HTTPS, except for a loopback provider that the user selects.
      if (url.protocol !== "https:" && !(url.protocol === "http:" &&
          ["localhost", "127.0.0.1", "[::1]"].includes(url.hostname))) {
        throw new Error("The browser provider needs HTTPS or loopback HTTP.");
      }
      return fetchLease(relay
        ? { broker: relay, upstream: url.origin, paths: [url.pathname + url.search] }
        : { origins: [url.origin] });
    });
  if (provider.relay) config.set_broker(brokerCall(provider.relay));
  const gateway = new BrowserGateway(config, store);
  await gateway.restore_turns();
  return gateway;
}, body_limit);
