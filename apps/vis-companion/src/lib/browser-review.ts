import { selectedBrowserSession } from './browser-profiles';
import { createContext, useMemo, type Dispatch, type SetStateAction } from 'react';
import type { BrowserComment } from '@/components/BrowserComments';
import { describe } from '@/components/BrowserComments/feedback';
import { browserScope } from './browser-profile';
import { designAnnotation, type ComposerPaste } from './paste';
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
  for (const tab of groups(tree).flatMap(group => group.tabs)) {
    if (tab.kind !== 'browser') continue;
    const key = selectedBrowserSession(scope, browserSession(scope, sid, tab.id));
    const notes = heldCell<BrowserComment[]>(key + ':comments', []).read();
    const note = notes.find(item => item.id === paste.id && describe(item) === paste.content);
    if (!note) continue;
    heldCell<string | null>(storage + ':review-slot', null).write(tab.id);
    heldCell<BrowserComment | null>(key + ':review-comment', null).write(note);
    return true;
  }
  return false;
}

type Draft = {
  prompt: string;
  pastes: Map<string, ComposerPaste>;
  setPrompt: Dispatch<SetStateAction<string>>;
  setPastes: Dispatch<SetStateAction<Map<string, ComposerPaste>>>;
};

export const BrowserDraft = createContext<ReturnType<typeof useBrowserDraft> | null>(null);

// The composer owns the chips. Page coordinates stay in the tab's visit memory.
export function useBrowserDraft({ prompt, pastes, setPrompt, setPastes }: Draft) {
  return useMemo(() => ({
    contains(note: BrowserComment) {
      const paste = pastes.get(note.id);
      return paste && prompt.includes(paste.token);
    },
    change(previous: BrowserComment[], next: BrowserComment[]) {
      const removed = previous.filter(note => !next.some(item => item.id === note.id));
      const changed = next.filter(note => !previous.includes(note)).map(note =>
        designAnnotation(describe(note), note.number + ' ' + note.comment, 'Browser', note.id));
      setPastes(current => {
        const updated = new Map(current);
        for (const note of removed) updated.delete(note.id);
        for (const paste of changed) updated.set(paste.id, paste);
        return updated;
      });
      setPrompt(current => {
        let text = current;
        for (const note of removed) {
          const old = pastes.get(note.id);
          if (old) text = text.replaceAll(old.token, '');
        }
        for (const paste of changed) {
          const old = pastes.get(paste.id);
          text = old && text.includes(old.token)
            ? text.replaceAll(old.token, () => paste.token)
            : [text.trimEnd(), paste.token].filter(Boolean).join(' ');
        }
        return text;
      });
    },
  }), [prompt, pastes, setPrompt, setPastes]);
}
