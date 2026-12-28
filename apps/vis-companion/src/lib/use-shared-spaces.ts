import { useEffect, useState } from 'react';
import { listSharedSpaces, type SharedSpace } from './identity-chat';

type Spaces = SharedSpace[] | 'failed';

export function useSharedSpaces() {
  const [spaces, setSpaces] = useState<Spaces>();
  const [round, setRound] = useState(0);
  useEffect(() => {
    const abort = new AbortController();
    void listSharedSpaces(abort.signal).then(
      (result) => { if (!abort.signal.aborted) setSpaces(result); },
      () => { if (!abort.signal.aborted) setSpaces('failed'); },
    );
    return () => abort.abort();
  }, [round]);
  return { spaces, refresh: () => { setSpaces(undefined); setRound(value => value + 1); } };
}
