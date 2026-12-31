import { useEffect, useRef, useState, useSyncExternalStore } from 'react';
import { randomUuid } from '@/lib/uuid';
import type { GatewayClient } from '../lib/gateway';
import type { PluginManifest, PluginPackage } from '../lib/wire.generated';
import type { PluginKind } from '../lib/workspace';
import { isPluginPackage, pluginClient } from './client';

export function key(id: string): PluginKind {
  return `plugin:${id}`;
}

type Entries = Map<PluginKind, PluginManifest>;
const changed = 'vis.plugins.changed';
const stores = new WeakMap<GatewayClient, ReturnType<typeof createCatalog>>();

// One read and one timer per gateway reader, shared by Settings and all session panes.
// Other windows only receive an invalidation. Never put package data in storage.
function createCatalog(client?: GatewayClient) {
  let snapshot = { entries: new Map<PluginKind, PluginManifest>(), loaded: false, failure: '' };
  const listeners = new Set<() => void>();
  let pending: AbortController | undefined;
  let watchers = 0;
  let timer: ReturnType<typeof setInterval>;

  function publish(entries: Entries, failure = '') {
    snapshot = { entries, failure, loaded: true };
    for (const listener of listeners) listener();
  }

  async function refresh() {
    if (!client?.plugins) return;
    pending?.abort();
    const controller = new AbortController();
    pending = controller;
    try {
      const { plugins } = await client.plugins(controller.signal);
      if (controller.signal.aborted) return;
      const previous = snapshot.entries;
      if (!snapshot.loaded || snapshot.failure || plugins.length !== previous.size || plugins.some(item =>
        JSON.stringify(previous.get(key(item.id))) !== JSON.stringify(item))) {
        publish(new Map(plugins.map(item => [key(item.id), item])));
      }
      return snapshot.entries;
    } catch (reason) {
      // Keep the last known tabs during a temporary disconnect.
      if (!controller.signal.aborted) publish(snapshot.entries,
        reason instanceof Error ? reason.message : 'Could not load installed plugins.');
    } finally {
      if (pending === controller) pending = undefined;
    }
  }

  function poll() {
    if (!document.hidden && !pending) void refresh();
  }

  function invalidate(event: StorageEvent) {
    if (event.key === changed) void refresh();
  }

  function watch() {
    if (!client?.plugins) return;
    if (++watchers === 1) {
      poll();
      timer = setInterval(poll, 10000);
      document.addEventListener('visibilitychange', poll);
    }
    return () => {
      if (--watchers > 0) return;
      clearInterval(timer);
      document.removeEventListener('visibilitychange', poll);
    };
  }

  function subscribe(listener: () => void) {
    listeners.add(listener);
    window.addEventListener('storage', invalidate);
    return () => {
      listeners.delete(listener);
      if (listeners.size) return;
      window.removeEventListener('storage', invalidate);
      pending?.abort();
      pending = undefined;
      snapshot = { entries: new Map(), loaded: false, failure: '' };
    };
  }

  function notify() {
    try { localStorage.setItem(changed, randomUuid()); } catch { /* Polling is still available. */ }
  }

  function patch(id: string, value?: PluginManifest) {
    pending?.abort();
    pending = undefined;
    const entries = new Map(snapshot.entries);
    if (value) entries.set(key(id), value);
    else entries.delete(key(id));
    publish(entries);
    notify();
  }
  return { subscribe, read: () => snapshot, watch, refresh, patch, notify };
}

const empty = createCatalog();
function catalogFor(client?: GatewayClient) {
  if (!client) return empty;
  let store = stores.get(client);
  if (!store) stores.set(client, store = createCatalog(client));
  return store;
}

export function usePluginCatalog(client: GatewayClient | undefined, visible: boolean, select?: (id: PluginKind) => void) {
  const store = catalogFor(client);
  const { entries, loaded, failure } = useSyncExternalStore(store.subscribe, store.read);
  useEffect(() => {
    if (!visible) return;
    const stop = store.watch();
    return () => stop?.();
  }, [store, visible]);

  const [candidate, setCandidate] = useState<PluginPackage>();
  const [error, setError] = useState('');
  const [busy, setBusy] = useState(false);
  const input = useRef<HTMLInputElement>(null);
  const target = useRef<PluginManifest | undefined>(undefined);

  function choose(update?: PluginManifest) {
    target.current = update;
    input.current?.click();
  }

  function close() {
    if (busy) return;
    target.current = undefined;
    setCandidate(undefined);
    setError('');
  }

  async function inspect(file: File) {
    if (file.size > 16 * 1024 * 1024) return setError('Plugin package is too large.');
    try {
      const pkg: unknown = JSON.parse(await file.text());
      if (!isPluginPackage(pkg)) return setError('Choose a valid .visplugin package.');
      if (target.current && target.current.id !== pkg.manifest.id) {
        return setError('Choose a package with the ID ' + target.current.id + '.');
      }
      setCandidate(pkg);
    } catch {
      setError('Choose a valid .visplugin package.');
    }
  }

  async function install() {
    if (!client || !candidate || busy) return;
    setBusy(true);
    setError('');
    const { manifest } = candidate;
    const id = key(manifest.id);
    try {
      const previous = target.current ?? entries.get(id);
      await pluginClient(client, previous ?? { ...manifest, digest: undefined }).install(candidate);
      if (previous) store.patch(manifest.id, { ...manifest, disabled: previous.disabled, digest: undefined, grants: [] });
      else store.notify();
      const installed = (await store.refresh())?.get(id);
      target.current = undefined;
      setCandidate(undefined);
      if (installed && !installed.disabled) select?.(id);
    } catch (reason) {
      setError(reason instanceof Error ? reason.message : 'Installation failed.');
    }
    setBusy(false);
  }

  async function change(manifest: PluginManifest, op: 'enable' | 'disable' | 'uninstall') {
    if (!client) return;
    await pluginClient(client, manifest)[op]();
    if (op === 'uninstall') return store.patch(manifest.id);
    // Both transitions rotate the fingerprint. Stop running old code immediately
    // and only open enabled panels after receiving their new fingerprint.
    if (op === 'disable') store.patch(manifest.id, { ...manifest, disabled: true });
    else store.notify();
    await store.refresh();
  }

  async function permissions(manifest: PluginManifest, action: string, allowed: boolean) {
    if (!client || client.isMember || !manifest.digest || !manifest.network?.some(rule => rule.action === action)) {
      throw new Error('Reload plugins before changing permissions.');
    }
    const grants = manifest.network.map(rule => rule.action)
      .filter(name => name === action ? allowed : manifest.grants?.includes(name));
    await pluginClient(client, manifest).permissions(grants);
    // Drop the agent immediately, even if the new fingerprint is slow to arrive.
    store.patch(manifest.id, { ...manifest, digest: undefined, grants });
    await store.refresh();
  }

  return { entries, loaded, failure, refresh: store.refresh, change, permissions,
    choose, remove: store.patch, candidate, input, inspect, error, close, busy, install };
}
