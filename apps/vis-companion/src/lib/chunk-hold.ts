import { createContext, useContext, useEffect } from 'react';

/** Lets a part of a turn keep its chunk mounted while the reader has it open. */
export const ChunkHoldContext = createContext<{ hold: () => () => void } | null>(null);

/**
 * Keep the turn's chunk mounted while `held`: state that a reader opened lives in the
 * turn, and an emptied chunk would close it.
 */
export function useHoldChunk(held: boolean): void {
  const chunk = useContext(ChunkHoldContext);
  useEffect(() => (held && chunk ? chunk.hold() : undefined), [held, chunk]);
}
