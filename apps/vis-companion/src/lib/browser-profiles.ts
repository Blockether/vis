import { useState, useSyncExternalStore } from 'react';
import { randomUuid } from './uuid';
import { record } from './unchecked';

type Identity = { id: string; name: string; home?: string };
const original: Identity = { id: '', name: 'Default' };
const gatewayX: Identity = { id: 'gateway-x', name: 'X · Gateway', home: 'https://x.com/' };

// The profile is explicitly shared across Spaces of this gateway only.
export function xProfileScope(scope: string) {
  try {
    const parts: unknown = JSON.parse(scope);
    if (Array.isArray(parts) && typeof parts[0] === 'string' && parts[0]) {
      return JSON.stringify([parts[0], gatewayX.id]);
    }
  } catch { /* Offline panels use a local scope. */ }
  return JSON.stringify([scope, gatewayX.id]);
}

const listeners = new Set<() => void>();
function subscribe(notify: () => void) {
  listeners.add(notify);
  window.addEventListener('storage', notify);
  return () => { listeners.delete(notify); window.removeEventListener('storage', notify); };
}
function read(key: string) {
  try { return localStorage.getItem(key); } catch { return null; }
}
function identities(value: string | null) {
  const result = [original];
  try {
    const saved: unknown = JSON.parse(value ?? '[]');
    if (Array.isArray(saved)) for (const item of saved) {
      const row = record<Identity>(item);
      if (typeof row?.id === 'string' && /^[a-f0-9-]{36}$/.test(row.id) &&
          typeof row.name === 'string' && row.name.trim() && row.name.length <= 40) {
        result.push({ id: row.id, name: row.name });
      }
    }
  } catch { /* Leave the existing store untouched. */ }
  return [...result, gatewayX];
}

export function profileSession(session: string, id: string) {
  return id ? JSON.stringify([session, id]) : session;
}

export function selectedBrowserSession(scope: string, session: string) {
  const selected = read('vis.browserTabProfile.' + session);
  return profileSession(session, identities(read('vis.browserProfiles.' + scope)).find(row => row.id === selected)?.id ?? '');
}

export function useBrowserProfiles(scope: string, session: string, native: boolean) {
  const catalog = 'vis.browserProfiles.' + scope;
  const selection = 'vis.browserTabProfile.' + session;
  const rows = identities(useSyncExternalStore(subscribe, () => read(catalog)));
  const selected = useSyncExternalStore(subscribe, () => read(selection));
  const current = (native && rows.find(row => row.id === selected)) || original;
  const [error, fail] = useState('');
  function choose(id: string, name?: string) {
    if (!native) return;
    try {
      if (name) {
        const saved = identities(read(catalog));
        if (saved.some(row => row.name.toLowerCase() === name.toLowerCase())) {
          fail('Choose a different profile name.');
          return;
        }
        localStorage.setItem(catalog, JSON.stringify([...saved.filter(row => row !== original && row !== gatewayX), { id, name }]));
      }
      localStorage.setItem(selection, id);
      fail('');
      for (const notify of listeners) notify();
    } catch { fail('Enable local storage to save browser profiles.'); }
  }
  return {
    scope: current === gatewayX ? xProfileScope(scope) : current.id ? JSON.stringify([scope, current.id]) : scope,
    session: profileSession(session, current.id),
    rows, current, error,
    select: (id: string) => choose(id),
    create: (name: string) => { if (name.trim()) choose(randomUuid(), name.trim()); },
  };
}

export type BrowserProfiles = ReturnType<typeof useBrowserProfiles>;
