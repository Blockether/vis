import { useState } from 'react';
import { Example, Field } from '@/design/Example';
import { Select } from './Select';

export const group = 'Controls';

const options = [
  { value: 'local', label: 'Local' },
  { value: 'remote', label: 'Remote' },
  { value: 'shared', label: 'Shared' },
];
export default function SelectExample() {
  const [value, setValue] = useState('local');
  const [empty, setEmpty] = useState('');
  const [values, setValues] = useState(['local']);
  return (
    <Example component="Select" summary="One choice or a filter in an anchored list.">
      <Field label="Single"><Select aria-label="Single" className="w-full" options={options} value={value} onValueChange={setValue} /></Field>
      <Field label="Placeholder"><Select aria-label="Placeholder" className="w-full" placeholder="Choose a place" options={options} value={empty} onValueChange={setEmpty} /></Field>
      <Field label="Multiple"><Select aria-label="Multiple" className="w-full" noneLabel="All places" options={options} value={values} onValueChange={setValues} /></Field>
      <Field label="Disabled option">
        <Select aria-label="Disabled option" className="w-full" options={options.map((option) => ({ ...option, disabled: option.value === 'remote' }))} value={value} onValueChange={setValue} />
      </Field>
      <Field label="Disabled"><Select aria-label="Disabled" className="w-full" disabled options={options} value={value} onValueChange={setValue} /></Field>
      <Field label="No options"><Select aria-label="No options" className="w-full" options={[]} value="" onValueChange={setEmpty} /></Field>
    </Example>
  );
}
