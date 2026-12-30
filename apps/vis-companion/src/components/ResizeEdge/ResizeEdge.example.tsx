import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { clampWidth } from '@/lib/chosen-width';
import { ResizeEdge } from './ResizeEdge';

export const group = 'Overlays';

const bounds = { min: 96, max: 240, step: 16 };

function Panel({ side }: { side: 'start' | 'end' }) {
  const [width, setWidth] = useState(160);
  return (
    <Row label={side}>
      <div className="flex h-24 w-full overflow-hidden border border-edge bg-ink">
        <div style={{ width }} className={'relative shrink-0 border-edge-strong bg-panel-2 p-(--layout-md) type-ui ' +
          (side === 'end' ? 'border-r' : 'ml-auto border-l')}>
          <ResizeEdge label={`Resize the ${side} example`} side={side} bounds={bounds} width={width}
            onWidth={(next) => setWidth(clampWidth(next, bounds))} />
          <output className="text-dialog-hint">{width} px</output>
        </div>
      </div>
    </Row>
  );
}

export default function ResizeEdgeExample() {
  return (
    <Example component="ResizeEdge" summary="The edge of a panel. Drag it, or focus it and use the arrow keys.">
      <Panel side="end" />
      <Panel side="start" />
    </Example>
  );
}
