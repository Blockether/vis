import { useState } from 'react';
import { Example, Field } from '@/design/Example';
import { ColorPicker } from './ColorPicker';

export const group = 'Controls';

export default function ColorPickerExample() {
  const palette = getComputedStyle(document.documentElement);
  const pens = ['err', 'primary', 'ok', 'link-fg'].map(role => ({
    value: palette.getPropertyValue('--palette-' + role).trim(),
    label: role,
  }));
  const [color, setColor] = useState(pens[3].value);
  const [custom, setCustom] = useState(pens[3].value);
  // A new key loads the picked colour into the open editor.
  const [picks, setPicks] = useState(0);
  return (
    <Example component="ColorPicker" summary="A swatch, pen presets or an open editor.">
      <Field label="Swatch"><ColorPicker label="Swatch" color={color} onColor={setColor} /></Field>
      <Field label="Presets"><ColorPicker label="Custom colour" color={color} onColor={setColor} presets={pens} /></Field>
      <Field label="Inline"><ColorPicker key={picks} inline label="Inline colour" color={custom} onColor={setCustom}
        onPick={() => { setCustom(pens[0].value); setPicks(picks + 1); }} /></Field>
    </Example>
  );
}
