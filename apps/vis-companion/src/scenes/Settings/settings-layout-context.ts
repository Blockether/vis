import { createContext } from 'react';

/**
 * Whether settings bands without their own `defaultOpen` start open. Settings opens
 * with every band folded. A search opens them all, so a folded band cannot hide a match.
 */
export const SettingsBandsOpen = createContext(false);
/**
 * Whether a panel stands inside a section band. Such a panel is a subsection: it does not
 * fold, and its name is one heading level lower.
 */
export const SettingsNested = createContext(false);
