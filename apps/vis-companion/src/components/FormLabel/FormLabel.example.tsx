import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Input } from '@/components/Input';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { useSaveStatus } from '@/lib/ui/use-save-status';
import { FormLabel } from './FormLabel';

export const group = 'Controls';

export default function FormLabelExample() {
  const mode = useVariants('Edit', 'Unsaved', 'Saving', 'Failed');
  const [saved, setSaved] = useState('Workspace');
  const [name, setName] = useState(saved);
  const [optional, setOptional] = useState(true);
  const [hint, setHint] = useState(true);
  const { status, setStatus } = useSaveStatus();
  const states = { Edit: status, Unsaved: 'dirty', Saving: 'saving', Failed: 'error' } as const;
  return (
    <Example component="FormLabel" summary="Edit the field and leave it to see the save confirmation. An asterisk marks optional fields." variants={mode}>
      <Preview controls={<>
        <Checkbox checked={optional} onCheckedChange={setOptional}>Optional</Checkbox>
        <Checkbox checked={hint} onCheckedChange={setHint}>Hint</Checkbox>
      </>}>
        <FormLabel className="w-full" label="Display name" optional={optional}
          hint={hint ? 'Shown in the session list.' : undefined} status={states[mode.selected]}>
          <Input value={name} readOnly={mode.selected !== 'Edit'} onChange={event => {
            setName(event.target.value);
            setStatus(event.target.value === saved ? 'idle' : 'dirty');
          }} onBlur={() => {
            if (name === saved) return;
            setSaved(name);
            setStatus('saved');
          }} />
        </FormLabel>
      </Preview>
    </Example>
  );
}
