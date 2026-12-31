import { useState } from 'react';
import { Input } from '@/components/Input/Input';
import { Example } from '@/design/Example';
import { useSaveStatus } from '@/lib/ui/use-save-status';
import { FormLabel } from './FormLabel';

export const group = 'Controls';

const examples = [
  ['Idle', 'Workspace', 'idle'],
  ['Unsaved', 'Workspace edits', 'dirty'],
  ['Saving', 'New workspace', 'saving'],
  ['Save failed', 'Team', 'error'],
] as const;

export default function FormLabelExample() {
  const [saved, setSaved] = useState('Workspace');
  const [name, setName] = useState(saved);
  const { status, setStatus } = useSaveStatus();
  return (
    <Example component="FormLabel" summary="An asterisk marks optional fields. Edit the first field and leave it to see the save confirmation.">
      <div className="grid w-full min-w-0 max-w-xl gap-(--layout-md)">
        <FormLabel label="Display name" optional hint="Shown in the session list." status={status}>
          <Input value={name} onChange={event => {
            setName(event.target.value);
            setStatus(event.target.value === saved ? 'idle' : 'dirty');
          }} onBlur={() => {
            if (name === saved) return;
            setSaved(name);
            setStatus('saved');
          }} />
        </FormLabel>
        {examples.map(([label, value, state]) => (
          <FormLabel key={state} label={label} status={state}>
            <Input value={value} readOnly />
          </FormLabel>
        ))}
      </div>
    </Example>
  );
}
