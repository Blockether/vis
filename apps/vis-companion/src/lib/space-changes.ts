import type { Session } from './types';

type Receiver = (base: string, root: string, row: Session) => void;

const listeners = new Set<Receiver>();

export function onSpaceChange(receive: Receiver): () => void {
  listeners.add(receive);
  return () => { listeners.delete(receive); };
}

export function notifySpaceChange(base: string, root: string, row: Session): void {
  for (const receive of listeners) receive(base, root, row);
}
