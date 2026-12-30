import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { FloatingWindow } from './FloatingWindow';

export const group = 'Overlays';

const hint = 'type-ui text-dialog-hint';

export default function FloatingWindowExample() {
  const [isOpen, setOpen] = useState(false);
  return (
    <Example component="FloatingWindow" summary="Drag the bar or resize the corner. A phone uses the full pane.">
      <Button aria-haspopup="dialog" onClick={() => setOpen(true)}>Open window</Button>
      {isOpen && (
        <FloatingWindow title="Example window" onClose={() => setOpen(false)}>
          <p className={`p-(--layout-gutter) ${hint}`}>The page behind this window stays visible.</p>
        </FloatingWindow>
      )}
    </Example>
  );
}
