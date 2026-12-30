import { useState } from 'react';
import { Input } from '@/components/Input/Input';
import { Example } from '@/design/Example';
import { FormLabel } from './FormLabel';

export const group = 'Controls';

const saveStates = ['idle', 'dirty', 'saving', 'saved', 'error'] as const;

export default function FormLabelExample() {
  const [name, setName] = useState('Workspace');
  return (
    <Example component="FormLabel" summary="A settings row with a hint and save status.">
      <div className="grid w-full min-w-0 max-w-xl gap-(--layout-md)">
        <FormLabel label="With hint" hint="Shown in the session list." tag={<span className="text-dialog-hint"> optional</span>}>
          <Input value={name} onChange={(event) => setName(event.target.value)} />
        </FormLabel>
        {saveStates.map((status) => (
          <FormLabel key={status} label={`Status ${status}`} status={status}>
            <Input value={name} onChange={(event) => setName(event.target.value)} />
          </FormLabel>
        ))}
      </div>
    </Example>
  );
}
