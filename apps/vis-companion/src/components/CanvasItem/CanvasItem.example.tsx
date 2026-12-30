import { useState } from 'react';
import { ToneMark } from '@/components/ViewTone/ViewTone';
import { Example } from '@/design/Example';
import { canvasItemWidth } from '@/lib/canvas';
import { liveViewFromWire } from '@/lib/live-view';
import type { ViewCanvasCard, ViewTone } from '@/lib/wire.generated';
import { CanvasItem, type CanvasTalkState } from './CanvasItem';

export const group = 'Canvas';

/** The layout of a canvas measures each item. Here the height is fixed. */
const items: (ViewCanvasCard & { height: number; talk?: CanvasTalkState })[] = [
  { id: 'card', height: 88, title: 'Import service', text: 'Reads the file and stores **each row**.', meta: '3 of 5',
    tone: 'running', icon: 'database', badges: ['Rust', 'Tests'], progress: 0.6, talk: 'open' },
  { id: 'long', height: 76, title: 'A long title that does not fit in one line', text: 'The text goes to the next line when the card has no more room.',
    tone: 'error', color: 'red', fill: 'soft', border: 'dashed' },
  { id: 'note', height: 160, kind: 'note', title: 'Question', text: 'Do we keep the old files?', talk: 'draft' },
  { id: 'shape', height: 120, kind: 'shape', shape: 'diamond', title: 'Valid?', color: 'blue', fill: 'soft', size: 'large' },
  { id: 'cylinder', height: 96, kind: 'shape', shape: 'cylinder', title: 'Store', color: 'teal', fill: 'solid', talk: 'resolved' },
  { id: 'text', height: 56, kind: 'text', title: 'First step', text: 'A heading without a border.', color: 'purple', icon: 'rocket' },
  { id: 'frame', height: 96, kind: 'frame', title: 'Release', text: 'A frame holds other items.', icon: 'checklist', caption: 'Caption under the item' },
];

const mark = (tone: ViewTone, className?: string) => <ToneMark tone={tone} className={className} />;
const node = liveViewFromWire({ id: 'items', title: 'Items', seq: 0, nodes: [{ id: 'canvas', type: 'canvas', cards: items }] })?.nodes[0];
const cards = node?.type === 'canvas' ? node.cards : [];

export default function CanvasItemExample() {
  const [selected, setSelected] = useState('card');
  const [talking, setTalking] = useState('');
  return (
    <Example component="CanvasItem" summary="One item of a canvas: a card, a note, a shape, a text or a frame. Click an item to select it.">
      <div data-canvas="items" className="flex w-full flex-wrap items-start gap-(--layout-xxl) border border-edge bg-ink p-(--layout-xxl)">
        {cards.map(card => {
          const { talk, height = 0 } = items.find(item => item.id === card.id) ?? {};
          const box = { id: card.id, x: 0, y: 0, depth: 0, caption: 0, width: canvasItemWidth(card), height };
          return (
            <div key={card.id} className={'relative' + (card.caption ? ' mb-(--layout-xxl)' : '')} style={{ width: box.width, height }}>
              <CanvasItem card={card} box={box} mark={mark} after="" isSelected={selected === card.id} onSelect={setSelected}
                talkCount={talk ? 2 : 0} talkState={talk} isTalkOpen={talking === card.id}
                onTalk={id => setTalking(talking === id ? '' : id)} />
            </div>
          );
        })}
      </div>
      <span role="status" className="type-ui text-dialog-hint">
        {talking ? 'Comments open on ' + cards.find(card => card.id === talking)?.title : 'No comments open'}
      </span>
    </Example>
  );
}
