import type { BrowserComment } from '@/components/BrowserComments/BrowserComments';
import { describe } from '@/components/BrowserComments/feedback';
import { browserScope } from './browser-profile';
import { designLabel, type ComposerPaste } from './paste';
import { heldCell, useVisitState } from './review-memory';
import { groups, restore } from './workspace';

export function workspaceKey(scope: string | ['loading', string | undefined], sid: string) {
  return JSON.stringify(['workspace', scope, sid]);
}

export function browserSession(scope: string, sid: string, slot: string) {
  return JSON.stringify(['browser', scope, sid, slot]);
}

export function useBrowserReviewTarget(storage: string) {
  return useVisitState<string | null>(storage + ':review-slot', null);
}

/** Only an existing tab can supply the page. A pasted URL never drives navigation. */
export function requestBrowserReview(base: string, sid: string, spaces: readonly string[] | undefined, paste: ComposerPaste) {
  const scope = browserScope(base, sid, spaces);
  if (!scope || !paste.content.startsWith('Browser feedback\n')) return false;
  const storage = workspaceKey(scope, sid);
  const { tree } = restore(storage, ['browser'], 'browser');
  const targets = groups(tree).flatMap(group => group.tabs).flatMap(tab => {
    if (tab.kind !== 'browser') return [];
    const key = browserSession(scope, sid, tab.id);
    const notes = heldCell<BrowserComment[]>(key + ':comments', []).read();
    return notes.length ? [{ key, slot: tab.id, notes }] : [];
  });
  const matches = targets.filter(tab => tab.notes.some(note => describe(note) === paste.content));
  const candidates = matches.length ? matches : targets.filter(tab =>
    tab.notes.some(note => designLabel(paste.token) === 'Browser · ' + note.label));
  const target = candidates.length === 1 ? candidates[0] : undefined;
  if (!target) return false;
  heldCell<string | null>(storage + ':review-slot', null).write(target.slot);
  heldCell(target.key + ':review-comments', false).write(true);
  return true;
}
