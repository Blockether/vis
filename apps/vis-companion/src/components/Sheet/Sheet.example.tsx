import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { DialogContent } from '@/components/Dialog/Dialog';
import { Example } from '@/design/Example';
import { Sheet, type SheetSide } from './Sheet';

export const group = 'Overlays';

const sides: readonly SheetSide[] = ['left', 'right', 'bottom'];
const hint = 'type-ui text-dialog-hint';

export default function SheetExample() {
  const [side, setSide] = useState<SheetSide>();
  const close = () => setSide(undefined);
  return (
    <Example component="Sheet" summary="A dialog that joins one edge of the window.">
      {sides.map((name) => <Button key={name} aria-haspopup="dialog" onClick={() => setSide(name)}>{name}</Button>)}
      {side && (
        <Sheet side={side} onOpenChange={close}>
          <DialogContent title={`Sheet: ${side}`} manageFocus onClose={close}>
            <p className={`p-(--layout-gutter) ${hint}`}>Click outside or press Escape to close.</p>
          </DialogContent>
        </Sheet>
      )}
    </Example>
  );
}
