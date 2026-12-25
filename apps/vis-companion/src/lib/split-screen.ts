import { type ComponentType, createElement, type ReactNode, useEffect, useState } from 'react';

import { warm } from './warm';

/**
 * A screen in its own chunk that mounts from memory once that chunk is in, and as
 * soon as the chunk arrives when a tap comes first.
 *
 * Not `lazy`: it suspends, and React 19 holds a fallback that it just showed for
 * 300 ms. Measured in Chromium, the first session that a launch opened stood 330 ms
 * on the empty sheet while the main thread was idle.
 */
export function splitScreen<P extends object>(
  load: () => Promise<ComponentType<P>>,
  fallback: ReactNode | ((props: P) => ReactNode),
): { Screen: ComponentType<P>; warm: () => void } {
  let loaded: ComponentType<P> | null = null;
  let loading: Promise<ComponentType<P>> | null = null;
  const read = () => {
    loading ??= load().then(
      (screen) => (loaded = screen),
      (cause: unknown) => {
        // A failed chunk is asked for again at the next mount.
        loading = null;
        throw cause;
      },
    );
    return loading;
  };
  function Screen(props: P) {
    // Chosen once for each mount: a new element type later would mount the screen again.
    const [chunk, setChunk] = useState<{ Loaded: ComponentType<P> | null; failure?: { cause: unknown } }>(() => ({ Loaded: loaded }));
    const isWaiting = !chunk.Loaded;
    useEffect(() => {
      if (!isWaiting) return;
      let isMounted = true;
      read().then(
        (Loaded) => { if (isMounted) setChunk({ Loaded }); },
        (cause: unknown) => { if (isMounted) setChunk({ Loaded: null, failure: { cause } }); },
      );
      return () => { isMounted = false; };
    }, [isWaiting]);
    // The error boundary above the screen shows a chunk that did not load.
    if (chunk.failure) throw chunk.failure.cause;
    if (chunk.Loaded) return createElement(chunk.Loaded, props);
    return typeof fallback === 'function' ? fallback(props) : fallback;
  }
  return { Screen, warm: () => warm(read()) };
}
