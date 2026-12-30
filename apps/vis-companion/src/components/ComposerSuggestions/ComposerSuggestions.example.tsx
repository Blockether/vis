import { useState, type ReactNode } from 'react';
import { ConversationComposerFrame } from '@/components/ConversationComposer/ConversationComposer';
import { Example } from '@/design/Example';
import type { SlashCommand } from '@/lib/types';
import type { FileSuggestion } from '@/lib/wire.generated';
import { ComposerSuggestions } from './ComposerSuggestions';

export const group = 'Composer';

const files: FileSuggestion[] = [
  { name: 'src/App.tsx', size: '18KB', age: '5m', status: 'modified' },
  { name: 'src/components/ComposerEditor/ComposerEditor.tsx', size: '8.1KB', age: '2h', status: 'clean' },
  { name: 'docs/plan.md', size: '1.4KB', age: '1d', status: 'untracked' },
];
const commands: SlashCommand[] = [
  { name: '/review', doc: 'Review the changes of this branch.' },
  { name: '/goal', doc: 'Set or manage the session goal.' },
  { name: '/compact', doc: 'Fold the older turns into a short summary, so that the next turn has more room for new work.' },
];
const choices = [{ id: 'files', label: 'Files' }, { id: 'commands', label: 'Commands' }, { id: 'none', label: 'No match' }];

function Card({ text, children }: { text: string; children: ReactNode }) {
  return (
    <div className="flex h-48 w-full flex-col justify-end">
      <ConversationComposerFrame>
        {children}
        <p className="px-(--layout-md) py-(--layout-sm) type-composer text-dialog-foreground">{text}</p>
      </ConversationComposerFrame>
    </div>
  );
}

export default function ComposerSuggestionsExample() {
  const [selected, setSelected] = useState(choices[0].id);
  const [file, setFile] = useState(files[0]);
  const [command, setCommand] = useState(commands[0]);
  return (
    <Example component="ComposerSuggestions" summary="The files or commands that complete the current word."
      variants={{ choices, selected, onSelect: setSelected }}>
      {selected === 'files' && <Card text={`Read @${file.name}`}>
        <ComposerSuggestions kind="files" items={files} selectedIndex={files.indexOf(file)} onSelect={setFile} />
      </Card>}
      {selected === 'commands' && <Card text={command.name}>
        <ComposerSuggestions kind="slashes" items={commands} selectedIndex={commands.indexOf(command)} onSelect={setCommand} />
      </Card>}
      {selected === 'none' && <Card text="/unknown">
        <ComposerSuggestions kind="slashes" items={[]} selectedIndex={0} onSelect={setCommand} />
      </Card>}
    </Example>
  );
}
