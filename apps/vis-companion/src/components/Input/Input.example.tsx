import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Field } from '@/design/Example';
import { Input } from './Input';

export const group = 'Controls';

export default function InputExample() {
  const [name, setName] = useState('Workspace');
  return (
    <Example component="Input" summary="Single-line and multiline fields.">
      <Field label="Default"><Input aria-label="Name" placeholder="Name" /></Field>
      <Field label="With action">
        <Input aria-label="Project name" placeholder="Project name" value={name} onChange={event => setName(event.target.value)}
          actionOutside action={<Button type="button" className="h-(--layout-control-height)" disabled={!name} onClick={() => setName('')}>Clear</Button>} />
      </Field>
      <Field label="Password"><Input aria-label="Password" type="password" autoComplete="off" defaultValue="example" /></Field>
      <Field label="Multiline"><Input multiline aria-label="Note" autoGrow placeholder="Write a note" /></Field>
    </Example>
  );
}
