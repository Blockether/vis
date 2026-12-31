import { useState } from 'react';
import { Example } from '@/design/Example';
import { Checkbox } from './Checkbox';

export const group = 'Controls';

export default function CheckboxExample() {
  const [checked, setChecked] = useState(true);
  const [mixed, setMixed] = useState<boolean | 'indeterminate'>('indeterminate');
  return (
    <Example component="Checkbox" summary="An independent choice, with or without a label.">
      <Checkbox checked={checked} onCheckedChange={setChecked}>Notifications</Checkbox>
      <Checkbox checked={mixed} onCheckedChange={setMixed}>All channels</Checkbox>
      <Checkbox disabled checked={false}>Disabled</Checkbox>
      <Checkbox aria-label="Select notifications" checked={checked} onCheckedChange={setChecked} />
    </Example>
  );
}
