import { useState } from 'react';
import { Example } from '@/design/Example';
import { CollapsibleContent, CollapsibleTrigger } from './Collapsible';

export const group = 'Controls';

const folds = ['step', 'thinking', 'muted', 'caption', 'branch', 'chronology', 'execution'] as const;
const hint = 'type-ui text-dialog-hint';

export default function CollapsibleExample() {
  const [open, setOpen] = useState<string>();
  return (
    <Example component="Collapsible" summary="A label that opens the content below it.">
      <div className="isolate grid w-full gap-x-(--layout-lg) sm:grid-cols-2">
        {folds.map((variant) => (
          <div key={variant} className="min-w-0">
            <CollapsibleTrigger variant={variant} open={open === variant} onOpenChange={(next) => setOpen(next ? variant : undefined)}
              tally={variant === 'execution' ? <span className="type-control-caption text-dialog-hint">3 steps</span> : undefined}>
              {variant}
            </CollapsibleTrigger>
            <CollapsibleContent open={open === variant} className={`py-(--layout-sm) ${hint}`}>Details of this row.</CollapsibleContent>
          </div>
        ))}
        <CollapsibleTrigger open={false} disabled>disabled</CollapsibleTrigger>
      </div>
    </Example>
  );
}
