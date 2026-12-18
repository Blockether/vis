import { useEffect } from 'react';
import { isLayerUp } from './edge-back';

/** The search dialog's field, as `SessionSearchDialog` labels it. */
const SEARCH_FIELD = 'input[aria-label="Search session titles and messages"]';

/**
 * Cmd/Ctrl+F or Alt+F opens the one search, from anywhere in the app. The search
 * lists the open session's hits first, so this is also find in the transcript.
 * With the search already open, the key selects its field again. App views and
 * diffs keep their own find. `code` because Option+F on a Mac types `ƒ`.
 */
export function useFindKey(onFind: (() => void) | null) {
  useEffect(() => {
    if (!onFind) return;
    const keydown = (event: KeyboardEvent) => {
      if (event.defaultPrevented) return;
      const command = event.ctrlKey || event.metaKey;
      const isF = event.code === 'KeyF' || event.key.toLowerCase() === 'f';
      if (command === event.altKey || event.shiftKey || !isF) return;
      if (event.target instanceof Element && event.target.closest('[data-app-surface], .app-diff')) return;
      const field = document.querySelector<HTMLInputElement>(SEARCH_FIELD);
      if (!field && isLayerUp()) return;
      event.preventDefault();
      event.stopPropagation();
      if (field) {
        field.focus();
        field.select();
      } else onFind();
    };
    window.addEventListener('keydown', keydown, true);
    return () => window.removeEventListener('keydown', keydown, true);
  }, [onFind]);
}
