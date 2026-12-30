import { useState } from 'react';
import { Example } from '@/design/Example';
import { RangeSlider } from './RangeSlider';

export const group = 'Controls';

const rangeChoices = [
  { id: 'horizontal', label: 'Horizontal' },
  { id: 'vertical', label: 'Vertical' },
  { id: 'disabled', label: 'Disabled' },
];

export default function RangeSliderExample() {
  const [value, setValue] = useState(40);
  const [selected, setSelected] = useState(rangeChoices[0].id);
  const vertical = selected === 'vertical';
  return (
    <Example component="RangeSlider" summary="Change the track without losing the current value."
      variants={{ choices: rangeChoices, selected, onSelect: setSelected }}>
      <RangeSlider aria-label="Value" aria-orientation={vertical ? 'vertical' : 'horizontal'}
        className={vertical ? 'h-28 w-11' : 'min-w-0 max-w-sm flex-1'} disabled={selected === 'disabled'}
        min={0} max={100} value={value} onChange={event => setValue(event.target.valueAsNumber)} />
      <output className="w-8 shrink-0 text-right emphasis-strong">{value}</output>
    </Example>
  );
}
