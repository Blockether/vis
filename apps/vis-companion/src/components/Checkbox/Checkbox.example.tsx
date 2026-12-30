import { useState } from 'react';
import { Example } from '@/design/Example';
import { Checkbox } from './Checkbox';

export const group = 'Controls';

const checkboxChoices = ['row', 'bare', 'icon'].map(id => ({ id, label: id }));

export default function CheckboxExample() {
  const [selected, setSelected] = useState('row');
  const [checked, setChecked] = useState(true);
  const [mixed, setMixed] = useState<boolean | 'indeterminate'>('indeterminate');
  return (
    <Example component="Checkbox" summary="An independent choice, with a mixed state."
      variants={{ choices: checkboxChoices, selected, onSelect: setSelected }}>
      {selected === 'row' && <div className="grid w-full max-w-sm">
        <Checkbox checked={checked} onCheckedChange={setChecked}>Notifications</Checkbox>
        <Checkbox checked={mixed} onCheckedChange={setMixed}>All channels</Checkbox>
        <Checkbox checked={false} disabled>Disabled</Checkbox>
      </div>}
      {selected === 'bare' && <>
        <Checkbox variant="bare" checked={checked} onCheckedChange={setChecked}>Notifications</Checkbox>
        <Checkbox variant="bare" checked disabled>Disabled</Checkbox>
      </>}
      {selected === 'icon' && <>
        <Checkbox variant="icon" aria-label="Notifications" checked={checked} onCheckedChange={setChecked} />
        <Checkbox variant="icon" aria-label="Unavailable" disabled checked={false} />
        <Checkbox variant="icon" aria-label="Required" disabled checked />
      </>}
    </Example>
  );
}
