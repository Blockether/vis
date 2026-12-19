import { createContext } from 'react';

export const TraceGrowthContext = createContext<(() => void) | null>(null);
