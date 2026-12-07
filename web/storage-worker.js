/// <reference lib="webworker" />
import { storeLock } from "./storage.js";
import sqliteInit from "./sqlite/index.mjs";
import init, { sqlite_schema, sqlite_vis_text, sqlite_vis_pack_text, sqlite_vis_pack_doc, sqlite_vis_doc, sqlite_vis_fork_input } from "./pkg/browser_storage.js";

const scope = /** @type {DedicatedWorkerGlobalScope} */ (/** @type {unknown} */ (self));
const conflict = Symbol("conflict");
const busy = Symbol("busy");
const generation = Symbol("generation");
const isFull = error => error?.name === "QuotaExceededError" || (error?.resultCode & 0xff) === 13;
// The OPFS VFS reports some browser write failures as SQLITE_IOERR.
const isUnavailable = error => isFull(error) || (error?.resultCode & 0xff) === 10;
const MAX_CALL = 16 * 1024 * 1024;
const modules = /* STORE_WASM_PINS */ null;

function wasm(asset) {
  return fetch(new URL(`./pkg/${asset.url}`, import.meta.url), {
    integrity: asset.integrity, redirect: "error", signal: AbortSignal.timeout(15000),
  });
}
/** @type {Promise<(text: string) => string | undefined> | undefined} */
let yaml;

/** @param {Record<string, string>} text */
async function decodeConfig(text) {
  const decoded = Object.create(null);
  for (const [path, content] of Object.entries(text)) {
    if (path.endsWith("/.mcp.json")) continue;
    try { JSON.parse(content); continue; } catch { /* Authored YAML needs the separate codec. */ }
    yaml ??= import("./pkg/browser_yaml.js").then(async module => {
      await module.default({ module_or_path: wasm(modules.yaml) });
      return module.parse_yaml;
    }).catch(error => { yaml = undefined; throw error; });
    const parsed = (await yaml)(content);
    if (parsed !== undefined) decoded[path] = JSON.parse(parsed);
  }
  return { text, decoded };
}

// SQLite can roll back a full-disk transaction itself. Do not mask the first
// error if there is no transaction left to roll back.
function transaction(db, run) {
  db.exec("BEGIN IMMEDIATE");
  try {
    const value = run();
    db.exec("COMMIT");
    return value;
  } catch (error) {
    try { db.exec("ROLLBACK"); } catch { /* SQLite already rolled it back. */ }
    throw error;
  }
}

const sessionTables = ["event_row", "event_cursor", "browser_workspace_file"];

function hasSession(db, sid) {
  return db.selectValue("SELECT 1 FROM session_soul WHERE id=?1", [sid]) === 1;
}

// Recover a delete if the worker stopped after removing the primary rows.
// Read at most one batch of identifiers at a time, not the file bodies.
function collectOrphans(db, sidecar) {
  transaction(sidecar, () => {
    for (const table of sessionTables) {
      let after = "";
      for (;;) {
        const ids = sidecar.selectValues(`SELECT DISTINCT sid FROM ${table} WHERE sid>?1 ORDER BY sid LIMIT 128`, [after]);
        if (!ids.length) break;
        for (const sid of ids) {
          if (!hasSession(db, sid)) sidecar.exec({sql: `DELETE FROM ${table} WHERE sid=?1`, bind: [sid]});
          after = sid;
        }
      }
    }
  });
}

async function open() {
  const [sqlite] = await Promise.all([sqliteInit(), init({ module_or_path: wasm(modules.storage) })]);
  const pool = await sqlite.installOpfsSAHPoolVfs({
    name: "vis-opfs", directory: ".vis-store", initialCapacity: 8, preserveOnInitFailure: true,
  });
  const db = new pool.OpfsSAHPoolDb("/store.db");
  for (const [name, codec] of Object.entries({ vis_text: sqlite_vis_text,
      vis_pack_text: sqlite_vis_pack_text, vis_pack_doc: sqlite_vis_pack_doc, vis_doc: sqlite_vis_doc })) {
    db.createFunction({ name, arity: 1, deterministic: true,
      xFunc: (_context, value) => codec(value ?? undefined) ?? null });
  }
  db.createFunction({ name: "vis_uuid", arity: 0, xFunc: () => crypto.randomUUID() });
  db.createFunction({ name: "vis_fork_input", arity: 2, deterministic: true,
    xFunc: (_context, frame, ids) => sqlite_vis_fork_input(frame ?? undefined, ids) ?? null });
  db.exec("PRAGMA foreign_keys=ON; PRAGMA journal_mode=DELETE; PRAGMA synchronous=FULL;");
  const schema = JSON.parse(sqlite_schema());
  if (db.selectValue(schema.empty)) db.exec("PRAGMA auto_vacuum=INCREMENTAL");
  transaction(db, () => {
    if (db.selectValue(schema.empty)) {
      db.exec(schema.ddl);
      db.exec({ sql: schema.write_version, bind: [schema.generation, Date.now()] });
    } else if (!db.selectValue(schema.version_table)) {
      throw generation;
    } else if (db.selectValue(schema.read_version) === schema.upgrade_from) {
      // Like Vis and the native store: upgrade a generation 27 store in place.
      db.exec(schema.upgrade);
    } else if (db.selectValue(schema.read_version) !== schema.generation) {
      throw generation;
    }
  });
  // Browser-only metadata is kept out of the generation 28 database.
  const sidecar = new pool.OpfsSAHPoolDb("/browser.db");
  sidecar.exec(`PRAGMA journal_mode=DELETE; PRAGMA synchronous=FULL;
    CREATE TABLE IF NOT EXISTS gateway_setting (owner TEXT PRIMARY KEY, settings TEXT NOT NULL);
    CREATE TABLE IF NOT EXISTS config_file (path TEXT PRIMARY KEY, text TEXT NOT NULL);
    CREATE TABLE IF NOT EXISTS sdk_state (owner TEXT NOT NULL, key TEXT NOT NULL, value TEXT NOT NULL,
      PRIMARY KEY (owner, key));
    CREATE TABLE IF NOT EXISTS automation_clock (id INTEGER PRIMARY KEY, at INTEGER NOT NULL);
    CREATE TABLE IF NOT EXISTS machine_order (id TEXT NOT NULL UNIQUE);
    CREATE TABLE IF NOT EXISTS site_brand (id INTEGER PRIMARY KEY, value TEXT NOT NULL);
    CREATE TABLE IF NOT EXISTS event_cursor (sid TEXT PRIMARY KEY, head INTEGER NOT NULL, floor INTEGER NOT NULL);
    CREATE TABLE IF NOT EXISTS event_row (sid TEXT NOT NULL, seq INTEGER NOT NULL, row TEXT NOT NULL,
      PRIMARY KEY (sid, seq));
    CREATE TABLE IF NOT EXISTS browser_workspace_file (sid TEXT NOT NULL, path TEXT NOT NULL, body TEXT NOT NULL,
      PRIMARY KEY (sid, path));`);
  collectOrphans(db, sidecar);
  return { db, sidecar };
}

// One page can own the OPFS handles at a time. Never clear or replace a busy pool.
/** @type {(value: Awaited<ReturnType<typeof open>>) => void} */
let ready;
/** @type {(reason: unknown) => void} */
let failed;
const opened = /** @type {Promise<Awaited<ReturnType<typeof open>>>} */ (new Promise((resolve, reject) => {
  ready = resolve;
  failed = reject;
}));
void opened.catch(() => {});
void Promise.resolve().then(() => navigator.locks.request(storeLock, { ifAvailable: true }, async lock => {
  if (!lock) throw busy;
  ready(await open());
  await new Promise(() => {}); // The worker lifetime owns the lock and handles.
})).catch(error => failed(error));

/** @param {Awaited<ReturnType<typeof open>>} databases @param {any} call */
function execute({ db, sidecar }, call) {
  if (call.op === "forget-session") {
    // The main delete commits first. All writes below run in this same worker.
    if (!hasSession(db, call.sid)) transaction(sidecar, () => {
      for (const table of sessionTables) sidecar.exec({sql: `DELETE FROM ${table} WHERE sid=?1`, bind: [call.sid]});
    });
    return null;
  }
  if (call.op === "sql" || call.op === "sidecar") {
    if (call.sid !== undefined && !hasSession(db, call.sid)) throw new Error("The session was deleted.");
    const target = call.op === "sql" ? db : sidecar;
    return transaction(target, () => call.statements.map(({ sql, values }) =>
      target.selectObjects(sql, values.map(v => typeof v === "boolean" ? Number(v) : v))));
  }
  if (call.op === "restore-snapshot") {
    return transaction(db, () => {
      if (call.key) {
        const existing = db.selectValue(`SELECT id FROM session_soul WHERE owner_id='local'
          AND json_extract(imported_from,'$.key')=?1`, [call.key]);
        if (existing) return { sid: existing, created: false };
      }
      const schema = new Map();
      for (const [table, row] of call.rows) {
        if (!["session_soul", "workspace", "session_state", "session_turn_soul",
          "session_turn_state", "session_turn_iteration", "session_attachment"].includes(table)) {
          throw new Error("Unknown snapshot table.");
        }
        if (!schema.has(table)) schema.set(table, db.selectValues("SELECT name FROM pragma_table_info(?1)", [table]));
        const columns = schema.get(table).filter(name => Object.hasOwn(row, name));
        const values = columns.map(name => {
          const value = row[name];
          if (value?.$vis === "bytes") return Uint8Array.fromBase64(value.value);
          if (value?.$vis === "integer") return BigInt(value.value);
          return value;
        });
        db.exec({sql:`INSERT INTO ${table} (${columns.join(",")}) VALUES (${columns.map(() => "?").join(",")})`, bind:values});
      }
      if (call.group) {
        db.exec({sql:`UPDATE session_soul SET group_id=?2,project_id=g.project_id,
          project_position=(SELECT coalesce(max(project_position)+1,0) FROM session_soul WHERE project_id=g.project_id)
          FROM session_group g WHERE session_soul.id=?1 AND g.id=?2`, bind:[call.sid,call.group]});
      }
      return { sid: call.sid, created: true };
    });
  }
  if (call.op === "snapshot") {
    // Use one read view. Preserve BLOB types instead of emitting byte indexes.
    return transaction(db, () => call.statements.map(({sql,values}) =>
      db.selectObjects(sql,values)));
  }
  if (call.op === "config") {
    const { paths, expected, edit } = call;
    return transaction(sidecar, () => {
      const entries = [];
      for (const path of paths) {
        const text = sidecar.selectValue("SELECT text FROM config_file WHERE path=?1", [path]);
        if (typeof text === "string") entries.push([path, text]);
      }
      const before = Object.fromEntries(entries);
      if (!edit) return before;
      if (!paths.includes(edit.path)) throw new Error("Unknown configuration file.");
      if (canonical(before) !== canonical(expected)) throw conflict;
      if (edit.text === null) sidecar.exec({ sql: "DELETE FROM config_file WHERE path=?1", bind: [edit.path] });
      else sidecar.exec({ sql: `INSERT INTO config_file VALUES (?1,?2)
        ON CONFLICT(path) DO UPDATE SET text=excluded.text`, bind: [edit.path, edit.text] });
      return null;
    });
  }
  if (call.op !== "settings") throw new Error("Unknown database operation.");
  const { owner, expected, changes } = call;
  return transaction(owner.key ? sidecar : db, () => {
    const before = owner.key
      ? JSON.parse(sidecar.selectValue("SELECT settings FROM gateway_setting WHERE owner=?1", [owner.key]) ?? "{}")
      : Object.fromEntries(db.selectObjects(owner.read, [owner.id]).map(r => [r.setting_id, JSON.parse(r.value)]));
    if (!changes) return before;
    if (canonical(before) !== canonical(expected)) throw conflict;
    const after = new Map(Object.entries(before));
    for (const [key, ...value] of changes) {
      if (value.length) after.set(key, value[0]);
      else after.delete(key);
      if (!owner.key) {
        if (value.length) db.exec({ sql: owner.upsert, bind: [owner.id, key, JSON.stringify(value[0])] });
        else db.exec({ sql: owner.remove, bind: [owner.id, key] });
      }
    }
    const result = Object.fromEntries(after);
    if (owner.key) sidecar.exec({ sql: `INSERT INTO gateway_setting VALUES (?1,?2)
      ON CONFLICT(owner) DO UPDATE SET settings=excluded.settings`, bind: [owner.key, JSON.stringify(result)] });
    return result;
  });
}

/** @param {any} value @returns {string} */
function canonical(value) {
  if (value === null || typeof value !== "object") return JSON.stringify(value);
  if (Array.isArray(value)) return `[${value.map(canonical).join(",")}]`;
  return `{${Object.keys(value).sort().map(key => `${JSON.stringify(key)}:${canonical(value[key])}`).join(",")}}`;
}

scope.onmessage = async ({ data, ports: [port] }) => {
  if (data !== "vis-store" || !port) return;
  try {
    const databases = await opened;
    port.onmessage = async ({ data: [id, text] }) => {
      try {
        if (typeof text !== "string" || text.length > MAX_CALL) throw new Error("Database call is too large.");
        const call = JSON.parse(text);
        const value = execute(databases, call);
        const snapshot = call.op === "snapshot";
        const typed = snapshot ? (_key, value) => value instanceof Uint8Array
          ? { $vis:"bytes", value:value.toBase64() }
          : typeof value === "bigint" ? { $vis:"integer", value:value.toString() } : value : undefined;
        const result = JSON.stringify({ ok: call.op === "config" && !call.edit ? await decodeConfig(value) : value }, typed);
        if (result.length > MAX_CALL) {
          if (snapshot) return port.postMessage([id, '{"ok":"snapshot-too-large"}']);
          throw new Error("Database reply is too large.");
        }
        port.postMessage([id, result]);
      } catch (error) {
        const kind = isUnavailable(error) ? "unavailable"
        : error === conflict || (error?.resultCode & 0xff) === 19 ? "conflict" : "failed";
        port.postMessage([id, JSON.stringify({ error: kind })]);
      }
    };
    port.postMessage("ready");
  } catch (error) {
    const code = error === busy ? "store-busy" : error === generation ? "store-generation-unsupported"
      : isFull(error) ? "store-quota-exceeded" : "store-unavailable";
    port.postMessage({ error: code });
    port.close();
    scope.postMessage("store-failed");
  }
};
