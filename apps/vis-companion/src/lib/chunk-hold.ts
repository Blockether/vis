import { createContext, useContext, useEffect, useState, type SetStateAction } from 'react';

/** Lets a part of a turn keep its chunk mounted while the reader has it open. */
export const ChunkHoldContext = createContext<{ hold: () => () => void; disclosures: Map<string, boolean> } | null>(null);

/**
 * Keep the turn's chunk mounted while `held`: state that a reader opened lives in the
 * turn, and an emptied chunk would close it.
 */
export function useHoldChunk(held: boolean): void {
  const chunk = useContext(ChunkHoldContext);
  useEffect(() => (held && chunk ? chunk.hold() : undefined), [held, chunk]);
}

/** The row id keeps repeated part keys in different turns independent. */
export const TurnDisclosureScope = createContext('');

/** A disclosure belongs to its turn, not to the current mount of the part. */
export function useChunkDisclosure(key: string): [boolean, (value: SetStateAction<boolean>) => void] {
  const chunk = useContext(ChunkHoldContext);
  const scope = useContext(TurnDisclosureScope);
  const id = JSON.stringify([scope, key]);
  const [open, setOpen] = useState(() => chunk?.disclosures.get(id) ?? false);
  return [open, (value) => {
    const current = chunk?.disclosures.get(id) ?? open;
    const next = typeof value === 'function' ? value(current) : value;
    if (chunk) {
      if (next) chunk.disclosures.set(id, true);
      else chunk.disclosures.delete(id);
    }
    setOpen(next);
  }];
}
