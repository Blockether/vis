import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { Toggle } from './Toggle';

export const group = 'Controls';

export default function ToggleExample() {
  const [pressed, setPressed] = useState(false);
  return (
    <Example component="Toggle" summary="A button that stays pressed.">
      <Row label="outline">
        <Toggle pressed={pressed} onPressedChange={setPressed}>Pin</Toggle>
        <Toggle defaultPressed>Follow</Toggle>
      </Row>
      <Row label="disabled">
        <Toggle disabled>Pin</Toggle>
        <Toggle pressed disabled>Follow</Toggle>
      </Row>
    </Example>
  );
}
