import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { CopyIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import { Dialog, DialogContent, DialogDescription, DialogPaneHeader } from './Dialog';

export const group = 'Overlays';

const dialogs = ['full', 'fit', 'wide', 'split', 'screen'] as const;

export default function DialogExample() {
  const [variant, setVariant] = useState<typeof dialogs[number]>();
  const close = () => setVariant(undefined);
  return (
    <Example component="Dialog" summary="A modal task. Its size follows the content.">
      {dialogs.map((name) => <Button key={name} aria-haspopup="dialog" onClick={() => setVariant(name)}>{name}</Button>)}
      <DialogPaneHeader className="w-full border border-edge" title="Pane header" subtitle="Beside the chat"
        actions={<Button variant="ghost" size="icon" aria-label="Copy"><CopyIcon className="size-(--icon-action)" /></Button>} />
      {variant && (
        <Dialog variant={variant} onOpenChange={close}>
          <DialogContent title={`Dialog: ${variant}`} subtitle="Example" manageFocus onClose={close} footer="Escape closes this dialog.">
            <div className="flex flex-col items-start gap-(--layout-md) p-(--layout-gutter)">
              <DialogDescription>The body scrolls. The header and footer stay in view.</DialogDescription>
              <Button onClick={close}>Done</Button>
            </div>
          </DialogContent>
        </Dialog>
      )}
    </Example>
  );
}
