import { useState } from 'react';
import { Button } from '@/components/Button';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { Input } from './Input';

export const group = 'Controls';

export default function InputExample() {
  const mode = useVariants('Text', 'Password', 'Multiline');
  const [name, setName] = useState('Workspace');
  const [note, setNote] = useState('');
  const [action, setAction] = useState(true);
  const [grow, setGrow] = useState(true);
  const [disabled, setDisabled] = useState(false);
  return (
    <Example component="Input" summary="Try an action beside a text field or let a note grow as you type." variants={mode}>
      <Preview controls={<>
        {mode.selected === 'Text' && <Checkbox checked={action} onCheckedChange={setAction}>Clear action</Checkbox>}
        {mode.selected === 'Multiline' && <Checkbox checked={grow} onCheckedChange={setGrow}>Auto grow</Checkbox>}
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
      </>}>
        <div className="grid w-full min-w-0">
          {mode.selected === 'Multiline' ? (
            <Input multiline disabled={disabled} aria-label="Note" autoGrow={grow} placeholder="Write a note"
              value={note} onChange={event => setNote(event.target.value)} />
          ) : mode.selected === 'Password' ? (
            <Input key="password" disabled={disabled} aria-label="Password" type="password" autoComplete="off" defaultValue="example" />
          ) : (
            <Input key="text" disabled={disabled} aria-label="Project name" placeholder="Project name" value={name}
              onChange={event => setName(event.target.value)} actionOutside={action}
              action={action && <Button type="button" className="h-(--layout-control-height)" disabled={disabled || !name}
                onClick={() => setName('')}>Clear</Button>} />
          )}
        </div>
      </Preview>
    </Example>
  );
}
