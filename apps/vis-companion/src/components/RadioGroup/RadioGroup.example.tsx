import { useState } from 'react';
import { Example, Field } from '@/design/Example';
import { RadioGroup } from './RadioGroup';

export const group = 'Controls';

const options = [
  { value: 'local', label: 'Local' },
  { value: 'remote', label: 'Remote' },
  { value: 'shared', label: 'Shared' },
];
export default function RadioGroupExample() {
  const [one, setOne] = useState<string | string[]>('local');
  const [many, setMany] = useState<string | string[]>(['local', 'shared']);
  return (
    <Example component="RadioGroup" summary="One choice or several from a short list.">
      <Field label="Single"><RadioGroup id="design-radio-one" label="Single" options={options} value={one} disabled={false} onChange={setOne} /></Field>
      <Field label="Multiple"><RadioGroup id="design-radio-many" label="Multiple" options={options} value={many} disabled={false} onChange={setMany} /></Field>
      <Field label="Disabled"><RadioGroup id="design-radio-off" label="Disabled" options={options} value="remote" disabled onChange={setOne} /></Field>
    </Example>
  );
}
