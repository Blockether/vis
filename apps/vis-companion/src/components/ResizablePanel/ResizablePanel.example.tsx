import { Example } from '@/design/Example';
import { ResizablePanel } from './ResizablePanel';

export const group = 'Sessions';

export default function ResizablePanelExample() {
  return (
    <Example component="ResizablePanel" summary="A panel beside the content. Drag its left edge to change the width.">
      <div className="relative h-56 w-full overflow-hidden border border-edge bg-ink">
        <p className="p-(--layout-lg) type-ui text-dialog-hint">The content stays under the panel.</p>
        <ResizablePanel panelKey="design-example" resizeLabel="Resize example panel">
          <p className="p-(--layout-lg) type-ui">The panel</p>
        </ResizablePanel>
      </div>
    </Example>
  );
}
