import { useCallback, useState } from 'react';

import type { GatewayClient } from './gateway';
import { keptNotice, storedSecrets, undoNames } from './secrets';
import type { SseEvent } from './types';

/**
 * WHAT MASKING TOOK, and the one verb a person has over it: Undo.
 *
 * Masking takes a value out of a message or a tool result on its way to the model and
 * says so through `secrets.stored`. The notice names the secrets; Undo forgets the ones
 * the person's own text produced. No step of this hook sees a value.
 */
export function useKeptSecrets(client: GatewayClient, sid: string) {
  // The Undo of a kept notice, tied to THAT notice's text: the composer has one notice
  // slot, and a later message in it must drop the action with it.
  const [undo, setUndo] = useState<{ notice: string; names: string[] } | null>(null);

  /** Answer the notice of a `secrets.stored` frame. */
  const keep = useCallback((event: SseEvent): string | null => {
    const stored = storedSecrets(event);
    const notice = keptNotice(stored);
    if (!notice) return null;
    const names = undoNames(stored);
    setUndo(names.length ? { notice, names } : null);
    return notice;
  }, []);

  /**
   * Forget what the kept notice named: only the rows the person's own text produced.
   * Answers the refusal to show, or `null` when every name went.
   */
  const undoKept = useCallback(async (): Promise<string | null> => {
    const names = undo?.names ?? [];
    setUndo(null);
    const failures = await Promise.all(
      names.map(async (name): Promise<Error | null> => {
        try {
          await client.deleteSessionSecret(sid, name);
          return null;
        } catch (cause) {
          return cause as Error;
        }
      }),
    );
    const failure = failures.find((answer) => answer !== null);
    return failure ? failure.message : null;
  }, [client, sid, undo]);

  return { undo, keep, undoKept };
}
