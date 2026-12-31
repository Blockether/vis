import { useState } from 'react';
import { Example, Field } from '@/design/Example';
import { ColorPicker } from './ColorPicker';

export const group = 'Controls';

export default function ColorPickerExample() {
  const [color, setColor] = useState(() =>
    getComputedStyle(document.documentElement).getPropertyValue('--palette-link-fg').trim());
  return (
    <Example component="ColorPicker" summary="Drag to choose a colour or enter HEX, RGB or HSL values.">
      <Field label="Inline"><ColorPicker label="Inline colour" color={color} onColor={setColor} /></Field>
    </Example>
  );
}
