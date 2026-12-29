import { useEffect, useMemo, useRef, useState } from 'react';

import type { GatewayClient } from './gateway';
import type { FilePreview } from './wire.generated';

/** The last part of a path. */
export function fileName(path: string): string {
  return path.slice(path.lastIndexOf('/') + 1) || path;
}

/** A file of the session as the gateway reads it, and what went wrong. */
export type SessionFileRead = {
  file: FilePreview | null;
  /** A `data:` URL of a picture. `<img src>` cannot carry the bearer header. */
  picture: string | null;
  failure: string | null;
  setFailure: (failure: string | null) => void;
  /** Read a media file again once for a new stream ticket. */
  mediaFailed: (media: Extract<FilePreview, { kind: 'media' }>) => void;
};

type Answer = { key: string; file: FilePreview | null; failure: string | null };

/** Read `path` from the session, around `line`. A new path or line starts a new read. */
export function useSessionFile(client: GatewayClient, sid: string, path: string, line?: number): SessionFileRead {
  const key = `${sid}\n${path}\n${line ?? ''}`;
  const [answer, setAnswer] = useState<Answer>({ key: '', file: null, failure: null });
  /** The media preview was read again once for a new ticket; a second error is final. */
  const isRenewed = useRef(false);

  useEffect(() => {
    if (!path) return;
    const abort = new AbortController();
    isRenewed.current = false;
    void client
      .readPath(sid, path, line, abort.signal)
      .then((file) => {
        if (!abort.signal.aborted) setAnswer({ key, file, failure: null });
      })
      .catch((cause: unknown) => {
        if (!abort.signal.aborted) setAnswer({ key, file: null, failure: (cause as Error).message });
      });
    return () => abort.abort();
  }, [client, sid, path, line, key]);

  const current = answer.key === key ? answer : { key, file: null, failure: null };
  const { file } = current;
  const picture = useMemo(
    () => (file?.kind === 'image' ? `data:${file.media_type};base64,${file.data}` : null),
    [file],
  );
  const setFailure = (failure: string | null) => setAnswer((held) => ({ ...held, key, failure }));

  // The ticket in the stream address has an expiry. A player that seeks after it gets
  // an error, so the file is read again once for a new address. Another error is final.
  const mediaFailed = (media: Extract<FilePreview, { kind: 'media' }>) => {
    if (isRenewed.current || Date.now() < media.expires_at) {
      setFailure(`Vis cannot play ${fileName(path)}.`);
      return;
    }
    isRenewed.current = true;
    void client
      .readPath(sid, path, line)
      .then((renewed) => setAnswer({ key, file: renewed, failure: null }))
      .catch((cause: unknown) => setFailure((cause as Error).message));
  };

  return { file, picture, failure: current.failure, setFailure, mediaFailed };
}
