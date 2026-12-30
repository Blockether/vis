import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { ToggleGroup, ToggleGroupItem } from './ToggleGroup';

export const group = 'Controls';

const options = [
  { value: 'local', label: 'Local' },
  { value: 'remote', label: 'Remote' },
  { value: 'shared', label: 'Shared' },
];

export default function ToggleGroupExample() {
  const [value, setValue] = useState('local');
  return (
    <Example component="ToggleGroup" summary="Pick one location. Arrow keys skip unavailable options.">
      <Row label="picker">
        <ToggleGroup type="single" variant="picker" aria-label="Location" value={value} onValueChange={setValue}>
          {options.map(({ value, label }) => (
            <ToggleGroupItem key={value} value={value} disabled={value === 'remote'}>{label}</ToggleGroupItem>
          ))}
        </ToggleGroup>
      </Row>
    </Example>
  );
}
