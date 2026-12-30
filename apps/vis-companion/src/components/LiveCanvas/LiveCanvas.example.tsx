import { useState } from 'react';
import type { AppNodeActions } from '@/components/AppNodes/AppNodes';
import { ToneMark } from '@/components/ViewTone/ViewTone';
import { Example, Row } from '@/design/Example';
import { liveViewFromWire } from '@/lib/live-view';
import type { ViewCanvasCard, ViewCanvasPattern, ViewThread, ViewTone } from '@/lib/wire.generated';
import { LiveCanvas } from './LiveCanvas';

export const group = 'Canvas';

const plan: ViewCanvasCard[] = [
  { id: 'read', title: 'Read the file', text: 'Checks each row.', tone: 'ok', icon: 'files' },
  { id: 'valid', kind: 'shape', shape: 'diamond', size: 'large', title: 'Valid?', color: 'blue', fill: 'soft', edges: [{ from: 'read' }] },
  { id: 'store', title: 'Store the rows', tone: 'running', progress: 0.4, edges: [{ from: 'valid', label: 'yes', tone: 'ok' }] },
  { id: 'report', title: 'Report the error', tone: 'warn', edges: [{ from: 'valid', label: 'no', line: 'dashed' }] },
  { id: 'note', kind: 'note', title: 'Open question', text: 'Do we keep the old file?', edges: [{ from: 'store', line: 'dotted', end_mark: 'none' }] },
];
const threads: ViewThread[] = [{ id: 'first', item_id: 'store', messages: [
  { id: 'm1', author: { kind: 'agent', name: 'Vis Agent' }, body: 'This step needs more memory for large files.', created_at: Date.UTC(2026, 10, 4, 9, 30) },
] }];
const steps: ViewCanvasCard[] = [
  { id: 'build', title: 'Build', tone: 'ok' },
  { id: 'test', title: 'Test', tone: 'running', edges: [{ from: 'build' }] },
];

function canvas(id: string, cards: ViewCanvasCard[], settings: { threads?: ViewThread[]; pattern: ViewCanvasPattern; is_locked?: boolean }) {
  const node = liveViewFromWire({ id, title: 'Plan', seq: 0, nodes: [{ id, type: 'canvas', is_selectable: true, cards, ...settings }] })?.nodes[0];
  if (node?.type !== 'canvas') throw new Error('Expected a canvas');
  return node;
}
const mark = (tone: ViewTone, className?: string) => <ToneMark tone={tone} className={className} />;
const locked = canvas('locked', steps, { pattern: 'grid', is_locked: true });

export default function LiveCanvasExample() {
  const [node, setNode] = useState(() => canvas('plan', plan, { pattern: 'dots', threads }));
  const draft: AppNodeActions['draft'] = async (_nodeId, { threadId, itemId, body }) => {
    setNode(held => ({ ...held, threads: itemId
      ? [...held.threads, { id: 'new-' + held.threads.length, item_id: itemId, messages: [], draft: body ?? '' }]
      : held.threads.map(thread => thread.id === threadId ? { ...thread, draft: body ?? undefined } : thread)
        .filter(thread => thread.messages.length || thread.draft) }));
    return { status: 'saved' };
  };
  return (
    <Example component="LiveCanvas" summary="A canvas that an agent draws. Drag to move, zoom with the bar, select an item or comment on it.">
      <Row label="with comments">
        <LiveCanvas node={node} mark={mark} app={{ draft, isReadOnly: false }}
          onSelect={(_nodeId, selected_ids) => setNode(held => ({ ...held, selected_ids }))} />
      </Row>
      <Row label="locked, read only"><LiveCanvas node={locked} mark={mark} /></Row>
    </Example>
  );
}
