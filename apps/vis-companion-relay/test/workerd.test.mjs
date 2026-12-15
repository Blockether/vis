import assert from "node:assert/strict";
import test from "node:test";
import { unstable_dev } from "wrangler";

test("workerd loads the compiled module and opens its own grants", async (t) => {
  const worker = await unstable_dev("src/index.ts", {
    local: true,
    port: 0,
    logLevel: "error",
    vars: { RELAY_SEAL_KEY: "workerd-test" },
    experimental: { disableExperimentalWarning: true },
  });
  t.after(() => worker.stop());
  const mint = await worker.fetch("/v1/grants", {
    method: "POST",
    body: JSON.stringify({ device_token: "a".repeat(64) }),
  });
  assert.equal(mint.status, 201);
  const { grant } = await mint.json();
  const push = await worker.fetch("/v1/push", {
    method: "POST",
    headers: { authorization: `Bearer ${grant}` },
    body: "{}",
  });
  // The missing alert is checked only after authentication. No provider call.
  assert.equal(push.status, 400);
  assert.equal((await push.json()).error.message, "title or body is required");
});
