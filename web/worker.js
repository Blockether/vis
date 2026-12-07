import { openBoot, BrowserConfig, body_limit } from "./boot.js";
import { configFor } from "./config.js";
import { registerGateway } from "./worker-host.js";

registerGateway(async ({token}, store, loadOpenApi, _holdTurn, _runtime, loadManual) => {
  const createGateway = await openBoot();
  const config = configFor(token, location, BrowserConfig);
  config.set_openapi_loader(loadOpenApi);
  config.set_manual_loader(loadManual);
  return createGateway(config, store);
}, () => body_limit());
