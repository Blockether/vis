// Cancel more turns than a browser keeps HTTP/1.1 connections for one
// origin, then run a turn. Each cancel must close its provider connection.
import assert from "node:assert/strict";
import { until, withHost } from "./holding-fixture.mjs";

const full = process.argv.includes("--full");
await withHost(async ({ browser, calls, waiting, start, gateway, session, turn, end }) => {
  assert.equal(await start(), null);
  const sid = await session("Provider cancel");
  for (let i = 0; i < 8; i++) {
    const prompt = `Cancel request ${i}`;
    const tid = await turn(sid, prompt);
    await until(() => calls.get(prompt) === 1, "The provider did not see the turn.");
    assert.equal((await gateway(`/v1/sessions/${sid}/turns/${tid}/cancel`, "POST"))[0], 202);
    await end(sid, tid, "cancelled");
    // The fixture forgets a held reply when its connection closes.
    await until(() => !waiting.has(prompt), `The browser kept the provider connection of cancel ${i + 1}.`, 5_000);
  }
  await end(sid, await turn(sid, "Short reply after cancels"), "completed");
  console.log(`${browser.version}: ${full ? "vis" : "vis-micro"}: 8 cancelled provider requests closed, next turn completed`);
}, { full });
