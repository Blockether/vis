import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { Select } from './Select';

export const group = 'Controls';

const options = [
  { value: 'local', label: 'Local' },
  { value: 'remote', label: 'Remote' },
  { value: 'shared', label: 'Shared' },
];

export default function SelectExample() {
  const mode = useVariants('Single', 'Multiple', 'Placeholder');
  const [value, setValue] = useState('local');
  const [empty, setEmpty] = useState('');
  const [values, setValues] = useState(['local']);
  const [disabled, setDisabled] = useState(false);
  const [remote, setRemote] = useState(false);
  const [noOptions, setNoOptions] = useState(false);
  const field = {
    'aria-label': 'Location', className: 'w-full', disabled,
    options: noOptions ? [] : options.map(option => ({ ...option, disabled: remote && option.value === 'remote' })),
  };
  return (
    <Example component="Select" summary="Choose a location or filter by several. Try disabling a single option or the whole field."
      variants={{ ...mode, onSelect: id => { if (id === 'Placeholder') setEmpty(''); mode.onSelect(id); } }}>
      <Preview controls={<>
        <Checkbox checked={remote} onCheckedChange={setRemote} disabled={noOptions}>Disable Remote</Checkbox>
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
        <Checkbox checked={noOptions} onCheckedChange={setNoOptions}>No options</Checkbox>
      </>}>
        {mode.selected === 'Multiple'
          ? <Select {...field} noneLabel="All places" value={values} onValueChange={setValues} />
          : <Select {...field} placeholder="Choose a place" value={mode.selected === 'Placeholder' ? empty : value}
              onValueChange={mode.selected === 'Placeholder' ? setEmpty : setValue} />}
      </Preview>
    </Example>
  );
}
