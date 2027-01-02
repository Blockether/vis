import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { PinIcon } from '@/components/Icons';
import { Switch } from '@/components/Switch';
import { Example } from '@/design/Example';
import { ItemPreview } from '@/design/ItemPreview';
import { Item } from './Item';

export const group = 'Controls';

const choices = [
  { id: 'checkbox', label: 'Checkbox' },
  { id: 'switch', label: 'Switch' },
  { id: 'action', label: 'Action' },
];

export default function ItemExample() {
  const [mode, setMode] = useState(choices[0].id);
  const [checked, setChecked] = useState(true);
  const [pinned, setPinned] = useState(false);
  return (
    <Example component="Item" summary="A single row. Put a control or an icon in the leading or trailing slot. Press anywhere on the row."
      variants={{ choices, selected: mode, onSelect: setMode }}>
      <ItemPreview>{({ position, disabled }) => {
        if (mode === 'action') {
          return <Item variant="outline" aria-pressed={pinned} selected={pinned} disabled={disabled}
            onClick={() => setPinned(!pinned)} {...{ [position]: <PinIcon filled={pinned} /> }}>
            <span className="flex-1">Pin Companion</span>
          </Item>;
        }
        const control = mode === 'switch'
          ? <Switch label="Companion" disabled={disabled} checked={checked} onCheckedChange={setChecked} />
          : <Checkbox disabled={disabled} checked={checked} onCheckedChange={setChecked} />;
        return <Item variant="outline" {...{ [position]: control }}><span className="flex-1">Companion</span></Item>;
      }}</ItemPreview>
    </Example>
  );
}
