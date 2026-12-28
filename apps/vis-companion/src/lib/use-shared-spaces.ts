import { useCallback, useEffect, useRef, useState } from 'react';
import { listSharedSpaces, type SharedSpace } from './identity-chat';

const changes = new EventTarget();
const REFRESH_MS = 10_000;
type Spaces = SharedSpace[] | 'failed';

export function refreshSharedSpaces() {
  changes.dispatchEvent(new Event('accesschange'));
}

export function useSharedSpaces(enabled = true) {
  const [spaces, setSpaces] = useState<Spaces>();
  const active = useRef<AbortController | null>(null);
  const refresh = useCallback(async () => {
    active.current?.abort();
    const abort = new AbortController();
    active.current = abort;
    try {
      const result = await listSharedSpaces(abort.signal);
      if (!abort.signal.aborted) setSpaces(result);
    } catch {
      if (!abort.signal.aborted) setSpaces('failed');
    }
    if (active.current === abort) active.current = null;
  }, []);
  useEffect(() => {
    if (!enabled) return;
    const check = () => { if (!document.hidden && !active.current) void refresh(); };
    const invalidate = () => { void refresh(); };
    let disposed = false;
    queueMicrotask(() => { if (!disposed) void refresh(); });
    changes.addEventListener('accesschange', invalidate);
    window.addEventListener('focus', check);
    window.addEventListener('online', check);
    document.addEventListener('visibilitychange', check);
    const timer = window.setInterval(check, REFRESH_MS);
    return () => {
      disposed = true;
      active.current?.abort();
      changes.removeEventListener('accesschange', invalidate);
      window.removeEventListener('focus', check);
      window.removeEventListener('online', check);
      document.removeEventListener('visibilitychange', check);
      window.clearInterval(timer);
    };
  }, [enabled, refresh]);
  return { spaces: enabled ? spaces : undefined, refresh };
}
