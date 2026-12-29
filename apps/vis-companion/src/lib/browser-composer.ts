import { createContext } from 'react';

/** A single focused Browser tab may hide this session's draft. */
export const BrowserComposer = createContext<{
  hiddenBy: string | null;
  hide: (slot: string | null) => void;
} | null>(null);
