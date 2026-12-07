// Match the example CSP in docs/WEB-HOSTING.md.
import { createHash } from "node:crypto";
import { runtimeSandboxSource } from "./runtime-package.js";

const hash = createHash("sha256").update(runtimeSandboxSource()).digest("base64");
export const hostingPolicy = ["default-src 'none'", `script-src 'self' 'sha256-${hash}' 'wasm-unsafe-eval'`,
  "worker-src 'self' data:", "connect-src 'self'", "frame-src 'self'", "img-src 'self' data:",
  "style-src 'self'", "media-src 'self' blob:", "font-src 'self'", "base-uri 'none'", "form-action 'none'",
  "frame-ancestors 'none'", "object-src 'none'"].join("; ");
