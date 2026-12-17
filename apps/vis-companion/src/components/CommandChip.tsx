import { inlineChip } from './ui/inline-chip-variants';
import { createContext } from 'react';
import type { SlashCommand } from '../lib/types';
import { SlashIcon } from './icons';

export const SlashCatalog = createContext<readonly SlashCommand[]>([]);

// A saved goal can appear before the first slash lookup in a reopened session.
const goal = { name: '/goal', doc: 'Set or manage the session goal.' };

function commandLabel(name: string) {
  return name.replace(/^\//, '').toUpperCase();
}

export function commandFor(name: string, catalog: readonly SlashCommand[]) {
  return catalog.find((item) => item.name === name) ?? (name === goal.name ? goal : undefined);
}

export function leadingCommand(text: string, catalog: readonly SlashCommand[]) {
  const name = /^\s*(\/\S+)/.exec(text)?.[1];
  return name ? commandFor(name, catalog) : undefined;
}

function tone(name: string) {
  switch (name) {
    case '/goal': return 'goal';
    case '/plan': return 'plan';
    case '/review': return 'review';
    case '/compact': return 'compact';
    case '/clear': return 'clear';
    default: return 'default';
  }
}

export function CommandChip({ command, editing = false, suggestion = false }: { command: SlashCommand; editing?: boolean; suggestion?: boolean }) {
  return (
    <span
      data-command={command.name}
      title={suggestion ? command.name : command.doc}
      className={inlineChip({ editing, tone: tone(command.name), className: suggestion ? 'min-w-0 justify-self-start' : undefined })}
    >
      <SlashIcon name={command.name} className="size-3" />
      <span className="truncate">{suggestion ? command.name : commandLabel(command.name)}</span>
    </span>
  );
}
