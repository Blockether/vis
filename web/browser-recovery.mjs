// Verify durable behavior across host lifecycles in a private profile.
import assert from "node:assert/strict";
import { until, withHost } from "./holding-fixture.mjs";

const full = process.argv.includes("--full");
await withHost(async ({ browser, address, origin, token, calls, waiting, start, gateway, session, turn, end, sql }) => {
  assert.equal(await start(), null);
  const sid = await session("Recovery session");
  const read = () => gateway(`/v1/sessions/${sid}`);
  assert.equal((await read())[1].title, "Recovery session");

  const tab = await browser.tab(address);
  try {
    assert.equal(await start(tab), "store-busy");
    assert.equal((await read())[1].title, "Recovery session");
  } finally { await tab.close(); }

  // Limit SQLite's backing file to its current pages. This induces the same
  // SQLITE_FULL transaction error on all engines without filling the profile.
  assert.deepEqual(await sql("CREATE TABLE fixture_quota (body BLOB)"), {ok: [[]]});
  const [{page_count: pages}] = (await sql("PRAGMA page_count")).ok[0];
  await sql(`PRAGMA max_page_count=${pages}`);
  assert.deepEqual(await sql("INSERT INTO fixture_quota VALUES (zeroblob(1048576))"), {error: "unavailable"});
  assert.deepEqual(await sql("SELECT count(*) AS rows FROM fixture_quota"), {ok: [[{rows: 0}]]});
  const quota = await until(async () => {
    const [status, row] = await gateway("/v1/sessions", "POST", {title: "Quota fixture", root: "/workspace"});
    if (status === 503) return row.error.type;
    assert.equal(status, 201, JSON.stringify(row));
    return false;
  }, "A full store did not refuse a public write.");
  assert.equal(quota, "store-unavailable");
  await sql("PRAGMA max_page_count=2147483646");
  if (!process.env.VIS_BROWSER) {
    // Chromium can also constrain the origin's real browser storage quota.
    await browser.call("Storage.overrideQuotaForOrigin", {origin, quotaSize: 1});
    try {
      assert.deepEqual(await sql("INSERT INTO fixture_quota VALUES (zeroblob(1048576))"), {error: "unavailable"});
    } finally { await browser.call("Storage.overrideQuotaForOrigin", {origin}); }
    assert.deepEqual(await sql("SELECT count(*) AS rows FROM fixture_quota"), {ok: [[{rows: 0}]]});
    assert.deepEqual(await sql("INSERT INTO fixture_quota VALUES (zeroblob(1048576))"), {ok: [[]]});
  }
  assert.equal((await read())[1].title, "Recovery session");

  const prompt = "Hold for page reload";
  const parked = await turn(sid, prompt);
  await until(() => calls.get(prompt) === 1, "The provider did not get the turn before reload.");
  await browser.evaluate(`import('/page.js').then(m => m.prepareReload(${JSON.stringify(token)}, { timeout_ms: 0, grace_ms: 3000 }))`);
  async function reload() {
    await browser.evaluate("window.oldPage = true");
    await browser.call("Page.reload");
    await until(() => browser.evaluate("!window.oldPage && document.readyState === 'complete'").catch(() => false),
      "Page did not reload.");
    assert.equal(await start(), null);
  }
  await reload();
  await end(sid, parked, "completed");
  assert.equal(calls.get(prompt), 2);

  const live = "Hold until the gateway page is lost";
  const continued = await turn(sid, live);
  await until(() => waiting.has(live), "The provider did not get the turn before reconnect.");
  await reload();
  // Chromium keeps the shared gateway through the reload, so the turn goes on.
  // Firefox and WebKit stop it with the page, and the new gateway cancels it.
  if (process.env.VIS_BROWSER) await end(sid, continued, "cancelled");
  else {
    assert.ok(waiting.has(live), "The reload stopped the shared gateway.");
    waiting.get(live)();
    await end(sid, continued, "completed");
  }
  assert.equal(calls.get(live), 1);

  const lost = "Hold for worker loss";
  const interrupted = await turn(sid, lost);
  await until(() => calls.get(lost) === 1, "The provider did not get the turn before worker loss.");
  await browser.restartWorker();
  assert.equal(await start(), null);
  await end(sid, interrupted, "cancelled");
  assert.deepEqual(await sql("SELECT status FROM session_turn_state WHERE session_turn_soul_id=?1", [interrupted]),
    {ok: [[{status: "interrupted"}]]});
  assert.equal(calls.get(lost), 1);
  assert.equal((await read())[1].title, "Recovery session");

  const [{generation}] = (await sql("SELECT generation FROM vis_schema WHERE id=1")).ok[0];
  // Generation 27 upgrades in place, so an older generation is the unsupported case.
  await sql("UPDATE vis_schema SET generation=?1 WHERE id=1", [generation - 2]);
  await browser.restartWorker();
  await browser.call("Page.navigate", {url: address + "?older"});
  assert.equal(await start(), "store-generation-unsupported");
  // Clearing browser storage removes both the registration and the OPFS store.
  if (!process.env.VIS_BROWSER) {
    await browser.call("Page.navigate", {url: "about:blank"});
    await browser.call("Storage.clearDataForOrigin", {origin, storageTypes: "all"});
  } else {
    await browser.evaluate(`(async () => {
      await (await navigator.serviceWorker.getRegistration())?.unregister();
      const root = await navigator.storage.getDirectory();
      await root.removeEntry('.vis-store', {recursive:true});
    })()`);
  }
  await browser.call("Page.navigate", {url: address + "?cleared"});
  await until(() => browser.evaluate(`location.href === ${JSON.stringify(address + "?cleared")} && document.readyState === 'complete'`).catch(() => false), "Fresh document did not load.");
  assert.equal(await start(), null);
  assert.equal((await read())[0], 404);
  assert.equal((await sql("SELECT generation FROM vis_schema WHERE id=1")).ok[0][0].generation, generation);
  console.log(`${browser.version}: ${full ? "vis" : "vis-micro"}: 7 recovery cases passed (busy, full transaction, parked reload, page loss, worker loss, old generation, fresh store)`);
}, { full });
