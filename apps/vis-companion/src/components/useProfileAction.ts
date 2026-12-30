import { useCallback, useEffectEvent, useLayoutEffect, useMemo } from 'react';
import { nativeTab } from '../lib/browser-profile';
import type { HostInvoke } from '../lib/private-links';

export type BrowserHost = 'web' | 'desktop' | 'mac';
type ProfileAction = { kind: 'downloads' | 'openDownloads' | 'passwords' | 'autofillSettings'
    | 'passwordImportOptions' | 'receivePasswords' | 'clearPasswords' }
  | { kind: 'clearData'; data: 'sites' | 'cache' | 'both'; since: number }
  | { kind: 'importPasswords'; source: 'safari' | 'chrome' }
  | { kind: 'revealDownload'; id: string };

// The native profile is available even when a tab has no page open.
export function useProfileAction(session: string, scope: string, invoke: HostInvoke | undefined, reset: () => void) {
  const native = useMemo(() => invoke ? nativeTab(session, scope) : null, [session, scope, invoke]);
  const onReset = useEffectEvent(reset);
  useLayoutEffect(() => {
    return native?.profile.subscribe(() => onReset());
  }, [native]);
  return useCallback((action: ProfileAction) => {
    if (!invoke || !native) return Promise.reject(new Error('Use the desktop app for this action.'));
    const { tab, profile } = native;
    const importing = action.kind === 'importPasswords' || action.kind === 'receivePasswords';
    if (importing && !profile.persistent) {
      return Promise.reject(new Error('Password import requires persistent storage. Enable it and restart Vis.'));
    }
    const update = () => invoke('browser_panel_update', {
      panel: tab.panel,
      action: action.kind === 'clearData' || importing || action.kind === 'clearPasswords'
        ? { ...action, profile: profile.id } : action,
    });
    if (action.kind === 'clearData') return profile.clear(action.data + '/' + action.since, update);
    return new Promise<unknown>((resolve, reject) => {
      tab.enqueue(async () => { resolve(await update()); }, reject);
    });
  }, [native, invoke]);
}

export function browserError(error: unknown) {
  return typeof error === 'string' ? error : error instanceof Error ? error.message : 'Browser action unavailable.';
}
