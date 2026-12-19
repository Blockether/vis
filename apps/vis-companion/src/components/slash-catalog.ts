import { createContext } from 'react';
import type { SlashCommand } from '../lib/types';

export const SlashCatalog = createContext<readonly SlashCommand[]>([]);

export function commandFor(name: string, catalog: readonly SlashCommand[]) {
  return catalog.find((item) => item.name === name) ?? (name === goal.name ? goal : undefined);
}

export function leadingCommand(text: string, catalog: readonly SlashCommand[]) {
  const name = /^\s*(\/\S+)/.exec(text)?.[1];
  return name ? commandFor(name, catalog) : undefined;
}

// A saved goal can appear before the first slash lookup in a reopened session.
const goal = { name: '/goal', doc: 'Set or manage the session goal.' };
