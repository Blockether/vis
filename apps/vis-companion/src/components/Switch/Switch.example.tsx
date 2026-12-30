import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { Switch } from './Switch';

export const group = 'Controls';

export default function SwitchExample() {
  const [checked, setChecked] = useState(true);
  return (
    <Example component="Switch" summary="Turns a setting on or off at once.">
      <Row label="default"><Switch label="Default" checked={checked} onCheckedChange={setChecked} /></Row>
      <Row label="sm"><Switch label="Small" size="sm" checked={checked} onCheckedChange={setChecked} /></Row>
      <Row label="busy"><Switch label="Busy" isBusy checked={checked} onCheckedChange={setChecked} /></Row>
      <Row label="disabled">
        <Switch label="Disabled off" disabled checked={false} />
        <Switch label="Disabled on" disabled checked />
      </Row>
    </Example>
  );
}
