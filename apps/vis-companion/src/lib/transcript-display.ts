/** Device-local transcript presentation, never an engine execution setting. */
import { useSyncExternalStore } from 'react';
import type { TranscriptForm } from './types';

/** Only forms from the old wire shape have an implicit language. */
export function formCodeLanguage(form: TranscriptForm): string {
  return form.display_language?.trim() || (form.block_kind ? '' : 'python');
}

/** Read code blocks from current and old transcripts and events. */
export function isRuntimeCodeBlock(form: TranscriptForm): boolean {
  if (form.block_kind) return form.block_kind === 'code';
  return form.tag !== 'user-bash' && formCodeLanguage(form) === 'python';
}

const CHANGE = 'vis:transcript-display';
let storageWritable = true;
let pinned = false;

/**
 * Show every switch at its starting value and never read storage. The HTML export calls this, so
 * an export always shows Compact steps with their code, whatever this browser chose before.
 */
export function pinTranscriptDisplay(): void {
  pinned = true;
}

const listeners = new Set<() => void>();

function notify(): void {
  for (const changed of [...listeners]) changed();
}

/**
 * Every turn reads a switch, so the window keeps one listener for all of them. Measured on
 * 2 000 turns, a listener pair for each mounted turn made each remount of far history pay
 * for adding and removing hundreds of window listeners.
 */
function subscribe(changed: () => void): () => void {
  if (!listeners.size) {
    globalThis.addEventListener?.(CHANGE, notify);
    globalThis.addEventListener?.('storage', notify);
  }
  listeners.add(changed);
  return () => {
    if (!listeners.delete(changed) || listeners.size) return;
    globalThis.removeEventListener?.(CHANGE, notify);
    globalThis.removeEventListener?.('storage', notify);
  };
}

/**
 * One switch, kept on this device. Only the word that differs from `initial` is read back,
 * so a missing or unknown stored value keeps the switch where it starts.
 */
function displaySwitch(key: string, words: { on: string; off: string }, initial: boolean, legacyKey?: string) {
  let fallback = initial;
  const read = (): boolean => {
    if (pinned) return initial;
    try {
      if (!storageWritable || !globalThis.localStorage) return fallback;
      let stored = localStorage.getItem(key);
      if (legacyKey) {
        const previous = localStorage.getItem(legacyKey);
        if (previous !== null) {
          stored ??= previous;
          fallback = initial ? stored !== words.off : stored === words.on;
          localStorage.setItem(key, stored);
          localStorage.removeItem(legacyKey);
        }
      }
      return initial ? stored !== words.off : stored === words.on;
    } catch {
      return fallback;
    }
  };
  const write = (on: boolean): void => {
    fallback = on;
    try {
      globalThis.localStorage?.setItem(key, on ? words.on : words.off);
      if (legacyKey) globalThis.localStorage?.removeItem(legacyKey);
    } catch {
      // Restricted storage: keep the choice for this page's lifetime.
      storageWritable = false;
    }
    globalThis.dispatchEvent?.(new Event(CHANGE));
  };
  const useSwitch = (): boolean => useSyncExternalStore(subscribe, read, () => initial);
  return { read, write, use: useSwitch };
}

const codeDisplay = displaySwitch(
  'vis.show_code',
  { on: 'shown', off: 'hidden' },
  true,
  'vis.show_python_code',
);

export const readCodeShown = codeDisplay.read;
export const setCodeShown = codeDisplay.write;
export const useCodeShown = codeDisplay.use;

/** Steps between two progress notes share one Activity unless the reader chose every step. */
const stepsSummarized = displaySwitch(
  'vis.summarize_steps',
  { on: 'summarized', off: 'separate' },
  true,
);

export const setStepsSummarized = stepsSummarized.write;
export const useStepsSummarized = stepsSummarized.use;
