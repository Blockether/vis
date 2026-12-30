import { createContext } from 'react';

/**
 * A trace calls it in the commit that adds earlier steps, with the height that the steps of
 * this commit take above the first step that stood there before.
 */
export const TraceGrowthContext = createContext<((above: number) => void) | null>(null);

/** True while the turns of a visit that opens at the end mount for the first time. */
export const TraceOpeningContext = createContext(false);
