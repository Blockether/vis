// Run scripted turns against an unattended browser gateway.
import assert from "node:assert/strict";
import { setTimeout as sleep } from "node:timers/promises";
import { protocol, until, withHost } from "./holding-fixture.mjs";

const flags = process.argv.slice(2);
assert.ok(flags.every(flag => ["--long", "--full", "--churn", "--retained"].includes(flag)),
  "Use: node web/browser-soak.mjs [--full] [--long] [--churn | --retained]");
const full = flags.includes("--full");
const long = flags.includes("--long");
const churn = flags.includes("--churn"), retained = flags.includes("--retained");
assert.ok(!(churn && retained));
const seconds = Number(process.env.VIS_SOAK_SECONDS ?? (long ? 1800 : 0));
const sampleEvery = Number(process.env.VIS_SOAK_SAMPLE_TURNS ?? 40);
assert.ok(Number.isSafeInteger(seconds) && seconds >= 0);
assert.ok(Number.isSafeInteger(sampleEvery) && sampleEvery > 0);
const mode = churn ? "churn" : retained ? "retained" : "mixed";
const batchCycles = Number(process.env.VIS_SOAK_BATCH_CYCLES ?? 0);
assert.ok(Number.isSafeInteger(batchCycles) && batchCycles >= 0 && (!batchCycles || churn && !seconds));
const batches = [];
// A heap census package (VIS_WEB_HEAP_CENSUS=1 bin/web-package) counts live gateway blocks by size.
const census = process.env.VIS_SOAK_HEAP_CENSUS === "1";

await withHost(async ({ browser, start, session, turn, end, gateway, calls, waiting, sql, token }) => {
  assert.equal(await start(), null);
  async function databaseStats(database) {
    const query = async text => {
      const answer = await sql(text, [], database);
      assert.ok(answer.ok, JSON.stringify(answer));
      return answer.ok[0];
    };
    const tables = await query("SELECT name FROM sqlite_schema WHERE type='table' ORDER BY name");
    const table = name => `"${name.replaceAll('"', '""')}"`;
    const counts = await query(tables.map(({name}) =>
      `SELECT '${name.replaceAll("'", "''")}' AS name, count(*) AS rows FROM ${table(name)}`).join(" UNION ALL "));
    const [pages] = await query("SELECT (SELECT page_count FROM pragma_page_count) AS pages, "
      + "(SELECT freelist_count FROM pragma_freelist_count) AS freePages, (SELECT page_size FROM pragma_page_size) AS pageBytes");
    const size = (table, column, where = "") =>
      `(SELECT coalesce(sum(length(CAST(${column} AS BLOB))), 0) FROM ${table} ${where})`;
    const [owners] = database === "sidecar" ? await query(`SELECT
      ${size("event_row", "row")} AS journalBytes,
      ${size("browser_workspace_file", "body")} AS workspaceBytes`) : await query(`SELECT
      ${size("session_state", "prompt_cache_state")} AS promptCacheBytes,
      ${size("session_turn_state", "ctx")} AS turnCheckpointBytes,
      ${size("session_agent", "checkpoint")} AS agentCheckpointBytes,
      ${size("gateway_pending_turn", "payload", "WHERE kind='parked'")} AS parkedBytes,
      ${size("gateway_pending_turn", "payload", "WHERE kind='queued'")} AS queuedBytes`);
    return { ...pages, ...owners, rows: Object.fromEntries(counts.map(({name, rows}) => [name, rows])) };
  }
  async function sample(turns, begun) {
    const opfs = await browser.evaluate(`(async () => {
      const dirs = {};
      async function size(dir, path) {
        let bytes = 0;
        for await (const entry of dir.values()) bytes += entry.kind === 'directory'
          ? await size(entry, path + '/' + entry.name) : (await entry.getFile()).size;
        dirs[path || '/'] = bytes;
        return bytes;
      }
      await size(await navigator.storage.getDirectory(), '');
      return dirs;
    })()`);
    const memory = browser.memory ? await browser.memory() : null;
    if (memory) {
      assert.ok(memory.some(row => row.script === "/turn-worker.js" && row.wasmBytes > 0), "No Wasm memory sample from the gateway.");
      assert.ok(memory.some(row => row.script === "/storage-worker.js" && row.wasmBytes > 0), "No Wasm memory sample from the storage worker.");
    }
    const [main, sidecar] = await Promise.all([databaseStats("sql"), databaseStats("sidecar")]);
    const result = { turns, seconds: (performance.now() - begun) / 1000, opfs, memory, main, sidecar };
    // A census sample leaves out /metrics: its per-session reply raises the Wasm high-water mark.
    if (batchCycles && !census) {
      result.owners = await browser.evaluate(`(async () => {
        const response = await fetch('/metrics', {headers:{authorization:${JSON.stringify(`Bearer ${token}`)},accept:'application/json','x-vis-protocol':'${protocol}'}});
        const row = await response.json();
        if (!response.ok || !row.per_session) throw new Error('Cannot read gateway metrics.');
        return {
          usageRows: Object.keys(row.per_session).length,
          usageKeyBytes: Object.keys(row.per_session).join('').length,
          turns: row.turns_total, tracked: row.sessions_tracked, replay: row.replay_events_retained,
          running: row.turns_running, streams: row.gateway_sse_clients,
        };
      })()`);
    }
    if (census) {
      result.census = await browser.evaluate(`(async () => {
        const response = await fetch('/v1/admin/heap-census', {headers:{authorization:${JSON.stringify(`Bearer ${token}`)},'x-vis-protocol':'${protocol}'}});
        if (!response.ok) throw new Error('Serve a heap census package: ' + response.status);
        return response.json();
      })()`);
    }
    if (seconds || batchCycles) console.log(JSON.stringify({ kind: "sample", mode, ...result }));
    return result;
  }
  let sid = await session("Soak warm-up");
  await end(sid, await turn(sid, "Warm the gateway"), "completed");
  if (churn) assert.equal((await gateway(`/v1/sessions/${sid}`, "DELETE"))[0], 204);
  const begun = performance.now(), latencies = [];
  const before = await sample(0, begun);
  let completed = 0, cancelled = 0, sampled = 0, cycles = 0;
  let midpoint, repeated;
  async function admit(prompt) {
    const started = performance.now();
    return { prompt, started, tid: await turn(sid, prompt) };
  }
  async function finish({prompt, tid, started}, cancel = false) {
    if (cancel) {
      await until(() => calls.get(prompt) === 1, "The provider did not see the turn before cancellation.");
      assert.equal((await gateway(`/v1/sessions/${sid}/turns/${tid}/cancel`, "POST"))[0], 202);
    }
    await end(sid, tid, cancel ? "cancelled" : "completed");
    // Firefox rejects the aborted provider Fetch but keeps its HTTP/1.1
    // connection. After six cancels no connection is free, so close it here.
    if (cancel) waiting.get(prompt)?.();
    latencies.push(performance.now() - started);
    if (cancel) cancelled++; else completed++;
  }
  for (let step = 0; ; step++) {
    if (step % 3 === 0 && step) {
      cycles++;
      if (churn) assert.equal((await gateway(`/v1/sessions/${sid}`, "DELETE"))[0], 204);
      const turns = completed + cancelled;
      if (batchCycles) {
        if (cycles % batchCycles === 0) batches.push(await sample(turns, begun));
        if (batches.length === 3) break;
      } else if (!midpoint && performance.now() - begun >= seconds * 500) {
        midpoint = await sample(turns, begun);
        sampled = turns;
      } else if (churn && midpoint && turns === midpoint.turns * 2) {
        repeated = await sample(turns, begun);
        sampled = turns;
      } else if (turns - sampled >= sampleEvery) {
        await sample(turns, begun);
        sampled = turns;
      }
      // Churn runs identical batches on either side of the midpoint.
      if (!batchCycles && performance.now() - begun >= seconds * 1000 && (!churn || turns >= midpoint.turns * 2)) break;
    }
    const key = String(step).padStart(8, "0");
    if (churn ? step % 3 === 0 : !retained && step % 12 === 0) {
      sid = await session(`Soak session ${key}`);
      if (churn) assert.deepEqual(await sql("INSERT INTO browser_workspace_file VALUES (?1,'work.txt',?2)",
        [sid, "work".repeat(4096)], "sidecar", sid), {ok: [[]]});
    }
    const started = performance.now();
    if (step % 3 === 0) await finish(await admit(`Short reply ${key}`));
    else if (step % 3 === 1) {
      // Queue two turns for the same session; both must settle exactly once.
      const held = `Hold for queued reply ${key}`;
      const first = await admit(held);
      await until(() => waiting.has(held), "The first turn did not reach the provider.");
      const next = await admit(`Long reply ${key} ${"sample text ".repeat(75)}`);
      const [status, row] = await gateway(`/v1/sessions/${sid}/turns?status=queued`);
      assert.equal(status, 200);
      assert.ok(row.turns.some(value => value.turn_id === next.tid), "The next turn did not queue.");
      waiting.get(held)();
      await Promise.all([finish(first), finish(next)]);
    } else await finish(await admit(`Cancel request ${key}`), true);
    if (seconds) await sleep(Math.max(0, 1000 - (performance.now() - started)));
  }
  const elapsedSeconds = (performance.now() - begun) / 1000;
  const after = batches.at(-1) ?? (midpoint && midpoint.turns === completed + cancelled
    ? midpoint : await sample(completed + cancelled, begun));
  assert.equal(calls.size, completed + cancelled + 1);
  assert.ok([...calls.values()].every(count => count === 1), "An admitted turn reached the provider twice.");
  const [{turns}] = (await sql("SELECT count(*) AS turns FROM session_turn_soul")).ok[0];
  assert.equal(turns, churn ? 0 : completed + cancelled + 1);
  latencies.sort((a, b) => a - b);
  const pct = fraction => Math.round(latencies[Math.ceil(latencies.length * fraction) - 1]);
  console.log(JSON.stringify({ kind: "summary", browser: browser.version, edition: full ? "vis" : "vis-micro",
    mode, elapsedSeconds, cycles, completed, cancelled, p50Ms: pct(0.5), p95Ms: pct(0.95), before, midpoint, repeated, after, batches }));
}, { full });
