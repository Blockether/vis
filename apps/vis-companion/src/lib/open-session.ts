import { createContext, useContext } from 'react';

/**
 * Opens another session of the same gateway, with a way back to the one that is open now.
 * The transcript draws the link deep inside memoized rows; only the screen knows the shell.
 * Nothing published means nothing to press: a story or an export leaves the link out.
 */
export const OpenSessionContext = createContext<((sid: string) => void) | null>(null);

export function useOpenSession(): ((sid: string) => void) | null {
  return useContext(OpenSessionContext);
}
