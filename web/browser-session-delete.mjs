// Check removal of session-owned OPFS rows and refusal of late writes.
import assert from "node:assert/strict";
import { until, withHost } from "./holding-fixture.mjs";

const full = process.argv.includes("--full");
await withHost(async ({ browser, start, session, turn, end, gateway, sql, waiting }) => {
  assert.equal(await start(), null);
  const deleted = await session("Deleted session");
  const kept = await session("Kept session");
  const orphan = await session("Deleted just before worker loss");
  const write = sid => sql("INSERT INTO browser_workspace_file VALUES (?1,'work.txt','private text')", [sid], "sidecar", sid);
  const files = sid => sql("SELECT path FROM browser_workspace_file WHERE sid=?1 ORDER BY path", [sid], "sidecar");
  for (const sid of [deleted, kept, orphan]) assert.deepEqual(await write(sid), {ok: [[]]});
  await end(deleted, await turn(deleted, "Before delete"), "completed");
  const active = "Hold for deletion";
  await turn(deleted, active);
  await until(() => waiting.has(active), "No provider request before deletion.");
  assert.equal((await gateway(`/v1/sessions/${deleted}`, "DELETE"))[0], 204);
  await until(() => !waiting.has(active), "Deletion left the active provider request open.");
  assert.equal((await gateway(`/v1/sessions/${deleted}`))[0], 404);
  assert.deepEqual(await files(deleted), {ok: [[]]});
  assert.deepEqual(await write(deleted), {error: "failed"});
  const journal = "SELECT count(*) AS rows FROM event_row WHERE sid=?1";
  assert.deepEqual(await sql(journal, [deleted], "sidecar"), {ok: [[{rows: 0}]]});
  assert.deepEqual(await sql("SELECT head FROM event_cursor WHERE sid=?1", [deleted], "sidecar"), {ok: [[]]});
  assert.deepEqual(await files(kept), {ok: [[{path: "work.txt"}]]});
  // Stop before sidecar cleanup: the next storage worker must collect the orphan.
  await end(orphan, await turn(orphan, "Before interruption"), "completed");
  assert.deepEqual(await sql("DELETE FROM session_soul WHERE id=?1", [orphan]), {ok: [[]]});
  await browser.restartWorker();
  await browser.call("Page.reload");
  await until(async () => await start().catch(() => undefined) === null, "The new store did not start.");
  assert.deepEqual(await sql(journal, [orphan], "sidecar"), {ok: [[{rows: 0}]]});
  assert.deepEqual(await files(orphan), {ok: [[]]});
  assert.deepEqual(await files(kept), {ok: [[{path: "work.txt"}]]});
  console.log(`${browser.version}: deleted runtime turn, OPFS files, journal, late writes and orphan recovery`);
}, { full });
