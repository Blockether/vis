import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example } from '@/design/Example';
import { Item } from './Item';

export const group = 'Controls';

export default function ItemExample() {
  const [checked, setChecked] = useState(false);
  return (
    <Example component="Item" summary="One row with a single action. Press anywhere on the row to toggle the checkbox.">
      <Item className="max-w-sm" leading={<Checkbox checked={checked} onCheckedChange={setChecked} />}>
        Include project files
      </Item>
    </Example>
  );
}
