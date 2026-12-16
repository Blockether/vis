import { createContext } from 'react';

/** The band cell where an app shows its header nodes (`header` in view.json). */
export const BandSlotContext = createContext<Element | null>(null);

/** Optional header slot for icon actions next to the sidebar tabs. */
export const BandActionsContext = createContext<Element | null>(null);
