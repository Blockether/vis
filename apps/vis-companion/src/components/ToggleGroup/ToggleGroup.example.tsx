import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { ToggleGroup, ToggleGroupItem } from './ToggleGroup';

export const group = 'Controls';

const options = [
  { value: 'local', label: 'Local' },
  { value: 'remote', label: 'Remote' },
  { value: 'shared', label: 'Shared' },
];

export default function ToggleGroupExample() {
  const mode = useVariants('Single', 'Multiple');
  const [value, setValue] = useState('local');
  const [values, setValues] = useState(['local']);
  const [remote, setRemote] = useState(true);
  const [disabled, setDisabled] = useState(false);
  return (
    <Example component="ToggleGroup" summary="Choose locations. Arrow keys skip unavailable options." variants={mode}>
      <Preview controls={<>
        <Checkbox checked={remote} onCheckedChange={setRemote}>Disable Remote</Checkbox>
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
      </>}>
        <ToggleGroup variant="picker" aria-label="Location" disabled={disabled} {...(mode.selected === 'Single'
          ? { type: 'single', value, onValueChange: setValue }
          : { type: 'multiple', value: values, onValueChange: setValues })}>
          {options.map(({ value, label }) => (
            <ToggleGroupItem key={value} value={value} disabled={remote && value === 'remote'}>{label}</ToggleGroupItem>
          ))}
        </ToggleGroup>
      </Preview>
    </Example>
  );
}
