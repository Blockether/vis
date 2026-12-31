import { useState } from 'react';
import { Example } from '@/design/Example';
import { Item } from '@/components/Item/Item';
import { Switch } from './Switch';

export const group = 'Controls';

export default function SwitchExample() {
  const [checked, setChecked] = useState(true);
  return (
    <Example component="Switch" summary="Turns a setting on or off at once.">
      <Item className="flex w-full max-w-sm items-center justify-between type-ui"
        trailing={<Switch label="Notifications" checked={checked} onCheckedChange={setChecked} />}>
        Notifications
      </Item>
    </Example>
  );
}
