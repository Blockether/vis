import { useState } from 'react';
import { Switch } from '@/components/Switch/Switch';
import { Example } from '@/design/Example';
import { canvasLayout } from '@/lib/canvas';
import { liveViewFromWire } from '@/lib/live-view';
import type { ViewCanvasCard, ViewCanvasEdge } from '@/lib/wire.generated';
import { CanvasArrowLabels, CanvasArrows } from './CanvasArrows';

export const group = 'Canvas';

const arrows: Omit<ViewCanvasEdge, 'from'>[] = [
  { label: 'solid', line: 'solid', end_mark: 'arrow' },
  { label: 'dashed', line: 'dashed', end_mark: 'triangle', tone: 'running', animation: 'flow' },
  { label: 'dotted', line: 'dotted', end_mark: 'circle', tone: 'ok' },
  { label: 'double', line: 'double', end_mark: 'diamond', tone: 'warn' },
  { label: 'thick', line: 'thick', end_mark: 'bar', tone: 'error', animation: 'pulse' },
  { label: 'both ends', line: 'solid', start_mark: 'circle', end_mark: 'arrow', color: 'purple', animation: 'dot' },
];

function layoutOf(isActive: boolean) {
  const cards: ViewCanvasCard[] = arrows.flatMap((arrow, row) => [
    { id: 'from-' + row, title: 'From', kind: 'shape', shape: 'pill', size: 'small', column: 0, row },
    { id: 'to-' + row, title: 'To', kind: 'shape', shape: 'pill', size: 'small', column: 1, row,
      edges: [{ ...arrow, from: 'from-' + row, is_active: isActive && !!arrow.animation }] },
  ]);
  const node = liveViewFromWire({ id: 'arrows', title: 'Arrows', seq: 0, nodes: [{ id: 'canvas', type: 'canvas', cards }] })?.nodes[0];
  if (node?.type !== 'canvas') throw new Error('Expected a canvas');
  return canvasLayout(node.cards);
}
const still = layoutOf(false);
const moving = layoutOf(true);

export default function CanvasArrowsExample() {
  const [isActive, setActive] = useState(false);
  const layout = isActive ? moving : still;
  return (
    <Example component="CanvasArrows" summary="The arrows of a canvas: lines, marks, tones and labels. Work can move along an arrow.">
      <div className="flex w-full items-center gap-(--layout-md) type-ui text-dialog-hint">
        <Switch className="switch-small" label="Show work" checked={isActive} onCheckedChange={setActive} />
        <span>Show work on the arrows</span>
      </div>
      <div data-canvas="arrows" className="w-full overflow-auto border border-edge bg-ink p-(--layout-lg)">
        <div className="relative mx-auto [zoom:0.75] @md/preview:[zoom:1]" style={{ width: layout.width, height: layout.height }}>
          <CanvasArrows layout={layout} />
          {layout.boxes.map(({ id, x, y, width, height }) => (
            <span key={id} className="absolute flex items-center justify-center border border-edge-strong bg-panel type-ui"
              style={{ left: x, top: y, width, height }}>{id.startsWith('from') ? 'From' : 'To'}</span>
          ))}
          <CanvasArrowLabels layout={layout} />
        </div>
      </div>
    </Example>
  );
}
