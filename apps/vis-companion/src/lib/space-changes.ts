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

const reveals = new Set<(id: string) => boolean>();

/** `receive` answers whether it shows that Space. */
export function onSpaceReveal(receive: (id: string) => boolean): () => void {
  reveals.add(receive);
  return () => { reveals.delete(receive); };
}

/** Ask the session list to bring one Space into view. False when the list does not hold it. */
export function revealSpace(id: string): boolean {
  let isFound = false;
  for (const receive of reveals) isFound = receive(id) || isFound;
  if (isFound) for (const show of shows) show();
  return isFound;
}

const shows = new Set<() => void>();

/** Runs when a reveal needs the list on the glass. */
export function onListReveal(show: () => void): () => void {
  shows.add(show);
  return () => { shows.delete(show); };
}
