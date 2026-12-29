import { useCallback, useEffect, useRef, useState } from 'react';
import { SpaceChatUnavailable, listSharedSpaces, type SharedSpace } from './identity-chat';

const changes = new EventTarget();
const REFRESH_MS = 10_000;
type Spaces = SharedSpace[] | 'failed';

export function refreshSharedSpaces() {
  changes.dispatchEvent(new Event('accesschange'));
}

export function useSharedSpaces(enabled = true, keepSelection = false) {
  const [spaces, setSpaces] = useState<Spaces>();
  const [generation, setGeneration] = useState(0);
  const [checking, setChecking] = useState(false);
  // A replacement request inherits an unresolved refusal, not the old grant.
  const refused = useRef(false);
  const active = useRef<AbortController | null>(null);
  const refresh = useCallback(async () => {
    active.current?.abort();
    const abort = new AbortController();
    active.current = abort;
    try {
      const result = await listSharedSpaces(abort.signal, () => {
        if (abort.signal.aborted) return;
        refused.current = true;
        setGeneration(value => value + 1);
        setChecking(true);
      });
      if (!abort.signal.aborted) {
        refused.current = false;
        setSpaces(result);
      }
    } catch (error) {
      if (!abort.signal.aborted) {
        const transient = !refused.current && keepSelection && error instanceof SpaceChatUnavailable;
        setSpaces(previous => transient && Array.isArray(previous)
          ? previous : 'failed');
      }
    }
    if (active.current === abort && !abort.signal.aborted) {
      active.current = null;
      setChecking(false);
    }
  }, [keepSelection]);
  useEffect(() => {
    if (!enabled) return;
    const check = () => { if (!document.hidden && !active.current) void refresh(); };
    const invalidate = () => { void refresh(); };
    let disposed = false;
    queueMicrotask(() => { if (!disposed) void refresh(); });
    changes.addEventListener('accesschange', invalidate);
    window.addEventListener('focus', check);
    window.addEventListener('online', invalidate);
    document.addEventListener('visibilitychange', check);
    const timer = window.setInterval(check, REFRESH_MS);
    return () => {
      disposed = true;
      active.current?.abort();
      changes.removeEventListener('accesschange', invalidate);
      window.removeEventListener('focus', check);
      window.removeEventListener('online', invalidate);
      document.removeEventListener('visibilitychange', check);
      window.clearInterval(timer);
    };
  }, [enabled, refresh]);
  return { spaces: enabled && (!checking || keepSelection) ? spaces : undefined, refresh, checking, generation };
}
