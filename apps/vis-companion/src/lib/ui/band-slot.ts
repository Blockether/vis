import { createContext } from 'react';

/** The band cell where an app shows its header nodes (`header` in view.json). */
export const BandSlotContext = createContext<Element | null>(null);
