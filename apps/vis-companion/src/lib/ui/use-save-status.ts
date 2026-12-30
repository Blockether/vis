import { createContext, type ReactNode, useCallback, useEffect, useRef, useState } from 'react';

export type SaveStatus = 'idle' | 'dirty' | 'saving' | 'saved' | 'error';

export function useSaveStatus() {
  const [status, update] = useState<SaveStatus>('idle');
  const timer = useRef<ReturnType<typeof setTimeout> | undefined>(undefined);
  useEffect(() => () => clearTimeout(timer.current), []);
  const setStatus = useCallback((next: SaveStatus) => {
    clearTimeout(timer.current);
    update(next);
    if (next === 'saved') timer.current = setTimeout(() => update('idle'), 2000);
  }, []);
  async function track(write: () => Promise<unknown> | void, onError?: (error: Error) => void) {
    if (status === 'saving') return;
    setStatus('saving');
    try {
      await write();
      setStatus('saved');
    } catch (error) {
      setStatus('error');
      onError?.(error instanceof Error ? error : new Error(String(error)));
    }
  }
  return { status, setStatus, track };
}

// List editors put their own legend in place of the outer row label.
export const SettingFeedback = createContext<ReactNode>(null);
