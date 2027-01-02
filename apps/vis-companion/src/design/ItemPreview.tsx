import { useState, type ReactNode } from 'react';
import { Preview } from './Example';
import { Checkbox } from '@/components/Checkbox';

type Settings = { position: 'leading' | 'trailing'; disabled: boolean };

/** Keep the same settings while comparing row types. */
export function ItemPreview({ children }: { children: (settings: Settings) => ReactNode }) {
  const [right, setRight] = useState(false);
  const [disabled, setDisabled] = useState(false);
  return (
    <Preview controls={<>
      <Checkbox checked={right} onCheckedChange={setRight}>Right side</Checkbox>
      <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
    </>}>
      <div className="grid w-full min-w-0">{children({ position: right ? 'trailing' : 'leading', disabled })}</div>
    </Preview>
  );
}
