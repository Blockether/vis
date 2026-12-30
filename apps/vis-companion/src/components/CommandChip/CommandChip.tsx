import { inlineChip } from '@/lib/ui/inline-chip-variants';
import type { SlashCommand } from '@/lib/types';
import { SlashIcon } from '@/components/Icons/Icons';

function commandLabel(name: string) {
  return name.replace(/^\//, '').toUpperCase();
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
      <SlashIcon name={command.name} className="size-(--icon-chip)" />
      <span className="truncate">{suggestion ? command.name : commandLabel(command.name)}</span>
    </span>
  );
}
