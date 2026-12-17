import { createContext } from 'react';
import type { SlashCommand } from '../lib/types';
import { SlashIcon } from './icons';

export const SlashCatalog = createContext<readonly SlashCommand[]>([]);

// A saved goal can appear before the first slash lookup in a reopened session.
const goal = { name: '/goal', doc: 'Set or manage the session goal.' };

export function commandLabel(name: string) {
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
    case '/goal': return 'border-ok/50 bg-ok/10 text-ok-ink';
    case '/plan': return 'border-link/50 bg-link/10 text-link';
    case '/review': return 'border-machine-purple/50 bg-machine-purple/10 text-you-message-foreground';
    case '/compact': return 'border-warn-edge bg-warn-surface text-warn';
    case '/clear': return 'border-err-edge bg-err/10 text-err-ink';
    default: return 'border-field-edge bg-code text-accent-ink';
  }
}

export function CommandChip({ command, editing = false }: { command: SlashCommand; editing?: boolean }) {
  return (
    <span
      data-command={command.name}
      title={command.doc}
      className={`inline-flex max-w-full items-center gap-1 whitespace-nowrap border px-1 font-mono text-meta font-semibold ${tone(command.name)} ${editing ? 'h-4 align-top leading-[14px]' : 'align-baseline leading-[12px]'}`}
    >
      <SlashIcon name={command.name} className={command.name === '/goal' ? 'size-[9px]' : editing ? 'size-2.5' : 'size-3'} />
      <span className="truncate">{commandLabel(command.name)}</span>
    </span>
  );
}
