import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { Toggle } from './Toggle';

export const group = 'Controls';

export default function ToggleExample() {
  const [pressed, setPressed] = useState(false);
  const [disabled, setDisabled] = useState(false);
  return (
    <Example component="Toggle" summary="A button that stays pressed.">
      <Preview controls={<>
        <Checkbox checked={pressed} onCheckedChange={setPressed}>Pressed</Checkbox>
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
      </>}>
        <Toggle pressed={pressed} disabled={disabled} onPressedChange={setPressed}>Pin</Toggle>
      </Preview>
    </Example>
  );
}
