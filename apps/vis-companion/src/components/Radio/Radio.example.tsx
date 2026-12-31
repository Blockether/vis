import { useState } from 'react';
import { Example } from '@/design/Example';
import { Radio } from './Radio';

export const group = 'Controls';

export default function RadioExample() {
  const [selected, setSelected] = useState('Local');
  return (
    <Example component="Radio" summary="Choose one option.">
      <div role="radiogroup" aria-label="Location" className="flex gap-(--layout-lg)">
        {['Local', 'Remote', 'Shared'].map(name => (
          <Radio key={name} checked={selected === name} disabled={name === 'Shared'}
            onCheckedChange={() => setSelected(name)}>{name}</Radio>
        ))}
      </div>
    </Example>
  );
}
