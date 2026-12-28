import type { GatewayClient } from './gateway';
import type { FileSuggestion } from './wire.generated';
import { registerMemoryOwner } from './perf';

type Reader = Pick<GatewayClient, 'suggestFiles'> & {
  cachedSession?: (sid: string) => { root?: string | null } | null;
};
type Listing = { sid: string; rows: FileSuggestion[]; at: number; bytes: number };
const FRESH_MS = 15_000;
const MAX_BYTES = 1024 * 1024;
const MAX_FOLDERS = 64;

// A client belongs to one URL/token pair. Even at the same root two sessions can
// have different grants. Never keep a client alive for its directory listings.
const caches = new WeakMap<Reader, FolderCache>();

export function fileFolders(client: Reader) {
  let cache = caches.get(client);
  if (!cache) {
    cache = new FolderCache(client);
    caches.set(client, cache);
    registerMemoryOwner('file folders', cache, (owner) => owner.memoryCells());
  }
  return cache;
}

class FolderCache {
  private readonly held = new Map<string, Listing>();
  private readonly flights = new Map<string, { sid: string; controller: AbortController; work: Promise<FileSuggestion[]> }>();
  private bytes = 0;
  private readonly client: Reader;

  constructor(client: Reader) {
    this.client = client;
  }

  *memoryCells() {
    for (const { sid, bytes, rows } of this.held.values()) {
      yield { source: 'file folders', session: sid, bytes, entries: rows.length };
    }
  }

  private drop(key: string) {
    this.bytes -= this.held.get(key)?.bytes ?? 0;
    this.held.delete(key);
  }

  forget(sid: string) {
    for (const [key, listing] of this.held) if (listing.sid === sid) this.drop(key);
    for (const [key, flight] of this.flights) {
      if (flight.sid !== sid) continue;
      this.flights.delete(key);
      flight.controller.abort();
    }
  }

  private key(sid: string, hidden: boolean, folder: string) {
    return JSON.stringify([sid, this.client.cachedSession?.(sid)?.root, hidden, folder]);
  }

  peek(sid: string, hidden: boolean, folder: string) {
    const listing = this.held.get(this.key(sid, hidden, folder));
    if (listing && Date.now() - listing.at < 60_000) return listing.rows;
  }

  read(sid: string, hidden: boolean, folder: string, refresh = false): Promise<FileSuggestion[]> {
    const key = this.key(sid, hidden, folder);
    const flight = this.flights.get(key);
    if (flight) return flight.work;
    const hit = this.held.get(key);
    if (!refresh && hit && Date.now() - hit.at < FRESH_MS) {
      this.held.delete(key);
      this.held.set(key, hit);
      return Promise.resolve(hit.rows);
    }
    // The request belongs to the cache, not the first view that asked for it.
    const controller = new AbortController();
    const work = this.client.suggestFiles(sid, '', controller.signal, 1000, hidden, folder).then((rows) => {
      controller.signal.throwIfAborted();
      if (key !== this.key(sid, hidden, folder)) throw new Error('Session folder changed.');
      // Estimate retained strings and row overhead without serializing the response.
      let bytes = 256 + key.length * 2;
      for (const row of rows) bytes += 160 + 2 * (row.name.length + row.size.length + row.age.length + row.status.length);
      this.drop(key);
      if (bytes <= MAX_BYTES) {
        this.held.set(key, { sid, rows, at: Date.now(), bytes });
        this.bytes += bytes;
        for (const oldest of this.held.keys()) {
          if (this.bytes <= MAX_BYTES && this.held.size <= MAX_FOLDERS) break;
          this.drop(oldest);
        }
      }
      return rows;
    }).catch((error) => {
      if (!controller.signal.aborted) this.drop(key);
      throw error;
    }).finally(() => {
      if (this.flights.get(key)?.controller === controller) this.flights.delete(key);
    });
    this.flights.set(key, { sid, controller, work });
    return work;
  }
}
