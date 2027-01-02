import { useState, type ReactNode } from 'react';
import { Checkbox } from '@/components/Checkbox';

type Settings = { position: 'leading' | 'trailing'; disabled: boolean };

/** Keep the same settings while comparing row types. */
export function ItemPreview({ children }: { children: (settings: Settings) => ReactNode }) {
  const [right, setRight] = useState(false);
  const [disabled, setDisabled] = useState(false);
  return (
    <div className="grid w-full min-w-0 max-w-sm gap-(--layout-lg)">
      {children({ position: right ? 'trailing' : 'leading', disabled })}
      <div className="flex flex-wrap items-center gap-x-(--layout-lg)">
        <Checkbox checked={right} onCheckedChange={setRight}>Right side</Checkbox>
        <Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>
      </div>
    </div>
  );
}
