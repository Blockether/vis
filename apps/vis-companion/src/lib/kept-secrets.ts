import { useCallback, useEffect, useState } from 'react';

import type { GatewayClient } from './gateway';
import { keptNotice, mergeSecrets, removedNotice, storedSecrets, undoNames } from './secrets';
import type { SecretInfo, SseEvent } from './types';

/**
 * WHAT THE SESSION KEEPS IN SECRET, and the two verbs a person has over it: forget one,
 * or open the list.
 *
 * Masking takes a value out of a message or a tool result on its way to the model and
 * says so through `secrets.stored`. Those frames keep this list current, and opening the
 * panel reads the gateway's own answer, because a session also holds secrets from before
 * this screen existed and from another device. No step of this hook sees a value: the
 * rows carry a name, a class and a reach.
 */
export function useKeptSecrets(client: GatewayClient, sid: string) {
  const [rows, setRows] = useState<SecretInfo[]>([]);
  const [isOpen, setIsOpen] = useState(false);
  const [error, setError] = useState<string | null>(null);
  // The name a delete is in flight for.
  const [busy, setBusy] = useState<string | null>(null);
  // The Undo of a kept notice, tied to THAT notice's text: the composer has one notice
  // slot, and a later message in it must drop the action with it.
  const [undo, setUndo] = useState<{ notice: string; names: string[] } | null>(null);

  useEffect(() => {
    if (!isOpen) return;
    const control = new AbortController();
    void client.sessionSecrets(sid, control.signal).then(
      (held) => {
        if (!control.signal.aborted) setRows(held);
      },
      (cause: unknown) => {
        if (!control.signal.aborted) setError((cause as Error).message);
      },
    );
    return () => control.abort();
  }, [client, isOpen, sid]);

  const toggle = useCallback(() => {
    setError(null);
    setIsOpen((was) => !was);
  }, []);
  const close = useCallback(() => setIsOpen(false), []);

  /** Fold a `secrets.stored` frame in, and answer the notice its rows make. */
  const keep = useCallback((event: SseEvent): string | null => {
    const stored = storedSecrets(event);
    const notice = keptNotice(stored);
    if (!notice) return null;
    setRows((current) => mergeSecrets(current, stored));
    const names = undoNames(stored);
    setUndo(names.length ? { notice, names } : null);
    return notice;
  }, []);

  /** Forget one stored secret. A secret from configuration refuses, and says why. */
  const remove = useCallback(
    async (name: string) => {
      setBusy(name);
      let removed = false;
      let refusal: string | null = null;
      try {
        removed = await client.deleteSessionSecret(sid, name);
      } catch (cause) {
        refusal = (cause as Error).message;
      }
      if (removed) setRows((current) => current.filter((row) => row.name !== name));
      setError(refusal ?? (removed ? null : removedNotice(name, false)));
      setBusy(null);
    },
    [client, sid],
  );

  /**
   * Forget what the kept notice named: only the rows the person's own text produced.
   * Answers the refusal to show, or `null` when every name went.
   */
  const undoKept = useCallback(async (): Promise<string | null> => {
    const names = undo?.names ?? [];
    setUndo(null);
    type Answer = { name: string; removed: boolean; failure?: Error };
    const answers: Answer[] = await Promise.all(
      names.map(async (name): Promise<Answer> => {
        let removed = false;
        let failure: Error | undefined;
        try {
          removed = await client.deleteSessionSecret(sid, name);
        } catch (cause) {
          failure = cause as Error;
        }
        return { name, removed, failure };
      }),
    );
    const gone = new Set(answers.filter((answer) => answer.removed).map((answer) => answer.name));
    if (gone.size) setRows((current) => current.filter((row) => !gone.has(row.name)));
    const failure = answers.find((answer) => answer.failure)?.failure;
    return failure ? failure.message : null;
  }, [client, sid, undo]);

  return { rows, isOpen, error, busy, undo, toggle, close, keep, remove, undoKept };
}
