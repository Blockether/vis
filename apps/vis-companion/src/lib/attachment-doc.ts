import { useCallback, useEffect, useMemo, useState } from 'react';

import type { GatewayClient } from './gateway';
import type { IterationAttachment } from './wire.generated';

/** The bytes of one version of a document, and the choice of another version. */
export function useAttachmentDoc({ client, sid, versions, startAt = 0, isWanted = false }: {
  client: GatewayClient;
  sid: string;
  versions: IterationAttachment[];
  startAt?: number;
  /** Fetch at mount, not on the first `onNeeded`. */
  isWanted?: boolean;
}) {
  // The bytes on screen, with the cut that they belong to.
  const [result, setResult] = useState<{ request: object; url: string | null }>();
  const [attempt, setAttempt] = useState(isWanted ? 1 : 0);
  const [shownAt, setShownAt] = useState(startAt);
  const cut = versions[shownAt] ?? versions[0];
  const iterationId = cut.iteration_id ?? '';
  const index = cut.index ?? 0;
  const onNeeded = useCallback(() => setAttempt((n) => n + 1), []);
  const request = useMemo(() => ({ client, sid, iterationId, index, attempt }), [client, sid, iterationId, index, attempt]);
  const current = result?.request === request ? result : null;

  useEffect(() => {
    if (!attempt || !iterationId || !sid) return;
    let alive = true;
    const release = client.retainAttachment(sid, iterationId, index);
    client
      .attachmentUrl(sid, iterationId, index)
      .then((next) => {
        if (alive) setResult({ request, url: next });
      })
      .catch(() => {
        if (alive) setResult({ request, url: null });
      });
    return () => {
      alive = false;
      release();
    };
  }, [client, sid, iterationId, index, attempt, request]);

  // An HTML page's note belongs to the cut whose bytes are on screen. Just after a
  // pick, there are no bytes on screen yet.
  const isShown = !!current?.url;
  const saveNote = useCallback(
    (text: string) => {
      client.setPageAgentNote(sid, iterationId, index, text).catch((error: unknown) => {
        console.warn('page note: save failed', { sid, iterationId, index, error });
      });
    },
    [client, sid, iterationId, index],
  );

  return {
    mime: cut.media_type ?? '',
    url: current?.url ?? null,
    failed: current?.url === null,
    shownAt,
    onPick: setShownAt,
    onNeeded,
    onAgentNote: isShown ? saveNote : undefined,
  };
}
