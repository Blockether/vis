import { createContext } from 'react';

/** A single settings page shares its title and actions with the dialog header. */
export const SettingsPage = createContext<{ title: string; actions: HTMLDivElement | null } | null>(null);
