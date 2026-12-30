import { createContext } from 'react';

/**
 * Labels, options, descriptions and metadata use one smaller type size under a
 * subheading. This keeps the subheading at the top of the reading order.
 */
export const CompactText = createContext(false);
