import { Capacitor } from '@capacitor/core';
import { Preferences } from '@capacitor/preferences';
import { useSyncExternalStore } from 'react';
import { bridged } from './bridge';
import { flag, optionalNumber, record } from './unchecked';

export type BrowserPreferences = {
  searchEngine: 'google' | 'duckduckgo' | 'bing';
  zoom: number;
  history: boolean;
  /** Shows the per-session permission action. Never grants a lease. */
  agentControl: boolean;
};

const key = 'vis.browserPreferences';
const defaults: BrowserPreferences = { searchEngine: 'google', zoom: 1, history: true, agentControl: true };
const listeners = new Set<() => void>();
let cached: BrowserPreferences = defaults;
let source: string | null | undefined;
let memory: string | undefined;
let restoring: { changes?: Partial<BrowserPreferences> } | undefined;

function read(): string | null {
  if (memory !== undefined) return memory;
  try {
    return globalThis.localStorage?.getItem(key) ?? null;
  } catch {
    return null;
  }
}

function normalize(value: unknown): BrowserPreferences {
  const raw = record<BrowserPreferences>(value);
  return {
    searchEngine: raw?.searchEngine === 'duckduckgo' || raw?.searchEngine === 'bing' ? raw.searchEngine : defaults.searchEngine,
    zoom: Math.min(2, Math.max(0.5, optionalNumber(raw?.zoom) ?? defaults.zoom)),
    history: flag(raw?.history) ?? defaults.history,
    agentControl: flag(raw?.agentControl) ?? defaults.agentControl,
  };
}

function decode(saved: string | null) {
  try {
    return saved ? normalize(JSON.parse(saved)) : defaults;
  } catch {
    return defaults;
  }
}

function snapshot(saved: string | null) {
  if (source !== saved) {
    source = saved;
    cached = decode(saved);
  }
  return cached;
}

export function getBrowserPreferences(): BrowserPreferences {
  // While mounted, storage events and local writes keep the snapshot current.
  return listeners.size ? cached : snapshot(read());
}

function refresh(value: string | null) {
  if (value === source) return;
  snapshot(value);
  for (const listener of listeners) listener();
}

function save(value: string) {
  try {
    localStorage.setItem(key, value);
    memory = undefined;
  } catch {
    // Keep this window consistent when the browser denies storage.
    memory = value;
  }
  refresh(value);
}

function update(patch: Partial<BrowserPreferences>) {
  const value = JSON.stringify(normalize({ ...getBrowserPreferences(), ...patch }));
  save(value);
  if (restoring) restoring.changes = { ...restoring.changes, ...patch };
  else if (Capacitor.isNativePlatform()) void bridged(() => Preferences.set({ key, value }), () => undefined);
}

function changed(event: StorageEvent) {
  if (event.key === key || event.key === null) refresh(read());
}

function subscribe(listener: () => void) {
  listeners.add(listener);
  if (listeners.size === 1) {
    window.addEventListener('storage', changed);
    snapshot(read());
    // Merge choices made during restore. Replacing the whole native copy
    // with defaults here could silently turn history back on.
    if (Capacitor.isNativePlatform() && source === null && !restoring) {
      restoring = {};
      void bridged(async () => (await Preferences.get({ key })).value, () => null).then(value => {
        const changes = restoring?.changes;
        restoring = undefined;
        if (changes) update({ ...decode(value), ...changes });
        else if (value && read() === null) save(value);
      });
    }
  }
  return () => {
    listeners.delete(listener);
    if (!listeners.size) window.removeEventListener('storage', changed);
  };
}

export function useBrowserPreferences() {
  return [useSyncExternalStore(subscribe, getBrowserPreferences), update] as const;
}
