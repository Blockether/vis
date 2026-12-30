import { Example, Row } from '@/design/Example';
import type { SlashCommand } from '@/lib/types';
import { CommandChip } from './CommandChip';

export const group = 'Composer';

const commands: SlashCommand[] = [
  { name: '/goal', doc: 'Set a goal' },
  { name: '/plan', doc: 'Plan before the work' },
  { name: '/review', doc: 'Review the changes' },
  { name: '/compact', doc: 'Make the context shorter' },
  { name: '/clear', doc: 'Clear the context' },
  { name: '/model', doc: 'Choose a model' },
];
const custom: SlashCommand = { name: '/summarize-the-open-questions-of-this-session', doc: 'A command of a project' };

export default function CommandChipExample() {
  return (
    <Example component="CommandChip" summary="A slash command inside a message. Each known command has its own tone.">
      <Row label="in a message">{commands.map((command) => <CommandChip key={command.name} command={command} />)}</Row>
      <Row label="in the composer">{commands.map((command) => <CommandChip key={command.name} command={command} editing />)}</Row>
      <Row label="suggestion">{commands.map((command) => <CommandChip key={command.name} command={command} suggestion />)}</Row>
      <Row label="long name"><div className="grid w-full min-w-0 max-w-64"><CommandChip command={custom} suggestion /></div></Row>
    </Example>
  );
}
