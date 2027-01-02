import { useState } from 'react';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { Checkbox } from './Checkbox';

export const group = 'Controls';

export default function CheckboxExample() {
  const mode = useVariants('Label', 'Icon only');
  const [checked, setChecked] = useState<boolean | 'indeterminate'>(true);
  const [disabled, setDisabled] = useState(false);
  return (
    <Example component="Checkbox" summary="A click on a mixed checkbox selects it." variants={mode}>
      <Preview controls={<>
        <Checkbox checked={checked === 'indeterminate'} onCheckedChange={on => setChecked(on ? 'indeterminate' : false)}>Mixed</Checkbox>
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
      </>}>
        <Checkbox aria-label="Notifications" checked={checked} disabled={disabled} onCheckedChange={setChecked}>
          {mode.selected === 'Label' ? 'Notifications' : null}
        </Checkbox>
      </Preview>
    </Example>
  );
}
