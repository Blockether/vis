import { useCallback, useEffect, useState } from 'react';
import type { GatewayClient } from './gateway';
import type { SessionVc } from './types';

type Held = Readonly<{ sid: string; vc: SessionVc }>;

// Keep the newer of two states of one session. An answer of an earlier read can
// arrive after a `session.vc` event.
function newer(current: Held | null, sid: string, vc: SessionVc): Held {
  if (current?.sid === sid && (current.vc.computed_at ?? 0) > (vc.computed_at ?? 0)) return current;
  return { sid, vc };
}

/**
 * The version-control state of a session. It never blocks the first paint: it is
 * null until the cached answer of `GET /v1/sessions/:sid/vc` or a `session.vc` event
 * arrives. `apply` takes the payload of a `session.vc` event.
 */
export function useSessionVc(client: GatewayClient, sid: string) {
  const [held, setHeld] = useState<Held | null>(null);
  useEffect(() => {
    const abort = new AbortController();
    client.sessionVc(sid, abort.signal).then(
      (vc) => setHeld((current) => newer(current, sid, vc)),
      () => undefined,
    );
    return () => abort.abort();
  }, [client, sid]);
  const apply = useCallback((vc: SessionVc) => setHeld((current) => newer(current, sid, vc)), [sid]);
  return [held?.sid === sid ? held.vc : null, apply] as const;
}
