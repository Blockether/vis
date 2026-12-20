import { useEffect } from 'react';

/** Cancel an outstanding read when the source changes or the panel closes. */
export function useAbortableLoad(load: (signal: AbortSignal) => Promise<void>, enabled = true) {
  useEffect(() => {
    if (!enabled) return;
    const controller = new AbortController();
    void load(controller.signal);
    return () => controller.abort();
  }, [enabled, load]);
}
