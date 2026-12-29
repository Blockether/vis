import { useCallback } from 'react';
import { useVisitState } from '../lib/review-memory';
import type { HostInvoke } from '../lib/private-links';

type ProfileAction = { kind: 'downloads' | 'openDownloads' | 'clearData' | 'passwords' | 'autofillSettings' }
  | { kind: 'revealDownload'; id: string };
// Keep a tab's command order across reloads and user-agent changes.
// Other tabs never wait for this tab's native view.
export function nativeTab() {
  const panel = Array.from(crypto.getRandomValues(new Uint8Array(16)));
  panel[6] = (panel[6] & 15) | 64;
  panel[8] = (panel[8] & 63) | 128;
  let pending = Promise.resolve();
  function enqueue(task: () => Promise<unknown>, failed: (error: unknown) => void) {
    pending = pending.then(task).then(() => {}, failed);
  }
  return { panel, enqueue };
}

// The profile belongs to this tab even on its empty start page.
export function useProfileAction(session: string, invoke: HostInvoke | undefined) {
  const [tab] = useVisitState(invoke ? session + ':native' : null, nativeTab);
  return useCallback((action: ProfileAction) => new Promise<unknown>((resolve, reject) => {
    if (!invoke) return reject(new Error('Use the desktop app for this action.'));
    tab.enqueue(async () => {
      resolve(await invoke('browser_panel_update', { panel: tab.panel, action }));
    }, reject);
  }), [tab, invoke]);
}

export function browserError(error: unknown) {
  return typeof error === 'string' ? error : error instanceof Error ? error.message : 'Browser action unavailable.';
}
