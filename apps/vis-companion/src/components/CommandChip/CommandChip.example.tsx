import { useState } from 'react';
import { Select } from '@/components/Select';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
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

const all = [...commands, custom];
const options = all.map(command => ({ label: command === custom ? 'Long command' : command.name, value: command.name }));

export default function CommandChipExample() {
  const mode = useVariants('Message', 'Composer', 'Suggestion');
  const [name, setName] = useState(commands[0].name);
  const command = all.find(command => command.name === name) ?? commands[0];
  return (
    <Example component="CommandChip" summary="Choose a command to see its tone and how its name fits." variants={mode}>
      <Preview controls={<Select aria-label="Command" options={options} value={name} onValueChange={setName} />}>
        <CommandChip command={command} editing={mode.selected === 'Composer'} suggestion={mode.selected === 'Suggestion'} />
      </Preview>
    </Example>
  );
}
