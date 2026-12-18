export type WebLogEntry = { at: number; text: string; bytes: number };
type LogState = { bytes: number; imported: boolean };

const LOGS = 'logs';
const STATE = 'state';
const BY_TIME = 'at';

/** Each record is written once. The byte budget and eviction are shared by all tabs. */
export function createWebLog(maxBytes: number, maxAgeMs: number) {
  let opening: Promise<IDBDatabase> | undefined;

  function open(): Promise<IDBDatabase> {
    opening ??= new Promise<IDBDatabase>((resolve, reject) => {
      const request = indexedDB.open('vis.diagnostics', 1);
      request.onupgradeneeded = () => {
        const db = request.result;
        db.createObjectStore(LOGS, { autoIncrement: true }).createIndex(BY_TIME, 'at');
        db.createObjectStore(STATE);
      };
      request.onsuccess = () => {
        const db = request.result;
        db.onversionchange = () => {
          db.close();
          opening = undefined;
        };
        resolve(db);
      };
      request.onerror = () => reject(request.error);
    }).catch((cause) => {
      opening = undefined;
      throw cause;
    });
    return opening;
  }

  async function update(entries: readonly WebLogEntry[], importing = false): Promise<void> {
    const db = await open();
    return new Promise((resolve, reject) => {
      const tx = db.transaction([LOGS, STATE], 'readwrite');
      tx.oncomplete = () => resolve();
      tx.onabort = () => reject(tx.error);
      const logs = tx.objectStore(LOGS);
      const state = tx.objectStore(STATE);
      const get = state.get(0);
      get.onsuccess = () => {
        const next: LogState = get.result ?? { bytes: 0, imported: false };
        if (importing && next.imported) return;
        if (importing) next.imported = true;
        const cutoff = Date.now() - maxAgeMs;
        for (const entry of entries) {
          if (entry.at < cutoff || entry.bytes > maxBytes) continue;
          logs.add(entry);
          next.bytes += entry.bytes;
        }
        // Scan only keys until we hit an entry to keep; read payloads only to evict.
        const oldest = logs.index(BY_TIME).openKeyCursor();
        oldest.onsuccess = () => {
          const cursor = oldest.result;
          if (!cursor || (Number(cursor.key) >= cutoff && next.bytes <= maxBytes)) {
            state.put(next, 0);
            return;
          }
          const key = cursor.primaryKey;
          const getEntry = logs.get(key);
          getEntry.onsuccess = () => {
            next.bytes -= (getEntry.result as WebLogEntry).bytes;
            logs.delete(key);
            cursor.continue();
          };
        };
      };
    });
  }

  async function read<T>(request: (db: IDBDatabase) => IDBRequest<T>): Promise<T> {
    const db = await open();
    return new Promise((resolve, reject) => {
      const result = request(db);
      result.onsuccess = () => resolve(result.result);
      result.onerror = () => reject(result.error);
    });
  }

  return {
    append: (entry: WebLogEntry) => update([entry]),
    importLegacy: (entries: readonly WebLogEntry[]) => update(entries, true),
    async hasImportedLegacy() {
      const state: LogState | undefined = await read((db) =>
        db.transaction(STATE).objectStore(STATE).get(0),
      );
      return state?.imported ?? false;
    },
    async retainedText(): Promise<string[]> {
      const entries: WebLogEntry[] = await read((db) =>
        db.transaction(LOGS)
          .objectStore(LOGS)
          .index(BY_TIME)
          .getAll(IDBKeyRange.lowerBound(Date.now() - maxAgeMs)),
      );
      return entries.map((entry) => entry.text);
    },
  };
}
