import { useId, useState } from 'react';
import { Example, Row } from '@/design/Example';
import { CollapsibleContent, CollapsibleTrigger } from './Collapsible';

export const group = 'Controls';

export default function CollapsibleExample() {
  const id = useId();
  const [open, setOpen] = useState(false);
  return (
    <Example component="Collapsible" summary="Expand a row to see its details.">
      <Row label="Details">
        <div className="min-w-0 flex-1">
          <CollapsibleTrigger open={open} aria-controls={open ? id : undefined} onOpenChange={setOpen}
            className="emphasis-strong text-white">
            Linked files
          </CollapsibleTrigger>
          <CollapsibleContent id={id} open={open} className="py-(--layout-sm) type-ui text-dialog-hint">
            README.md
          </CollapsibleContent>
        </div>
      </Row>
    </Example>
  );
}
