import { useState, type ComponentProps } from 'react';
import type { AppNodeActions } from '@/components/AppNodes/AppNodes';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { liveViewFromWire } from '@/lib/live-view';
import { CanvasThreads } from './CanvasThreads';

export const group = 'Canvas';

const at = Date.UTC(2026, 10, 4, 9, 30);
const minute = 60_000;
const start = liveViewFromWire({ id: 'plan', title: 'Plan', seq: 0, nodes: [{
  id: 'canvas', type: 'canvas',
  cards: [{ id: 'import', title: 'Import service' }, { id: 'store', title: 'Store' }, { id: 'report', title: 'Report' }],
  threads: [
    { id: 'rows', item_id: 'import', draft: 'Yes, and keep the old file.', messages: [
      { id: 'm1', author: { kind: 'agent', name: 'Vis Agent' }, body: 'The import reads each row twice. Shall I fix it?', created_at: at },
      { id: 'm2', author: { kind: 'human' }, body: 'Does it change the result?', created_at: at + 5 * minute },
      { id: 'm3', author: { kind: 'agent', name: 'Vis Agent' }, body: 'No. It is only slow.', created_at: at + 6 * minute },
    ] },
    { id: 'size', item_id: 'store', is_resolved: true, messages: [
      { id: 'm4', author: { kind: 'extension', name: 'Checks' }, body: 'The store is smaller than the limit.', created_at: at + 9 * minute },
    ] },
  ],
}] })?.nodes[0];

const views: { label: string; itemId: string | null; isSheet: boolean }[] = [
  { label: 'One item', itemId: 'import', isSheet: false },
  { label: 'All items', itemId: null, isSheet: false },
  { label: 'No comments', itemId: 'report', isSheet: false },
  { label: 'Sheet', itemId: 'store', isSheet: true },
];

export default function CanvasThreadsExample() {
  const [node, setNode] = useState<ComponentProps<typeof CanvasThreads>['node'] | undefined>(start?.type === 'canvas' ? start : undefined);
  // The panel takes the focus when it opens, so it starts closed.
  const [view, setView] = useState<typeof views[number]>();
  const [isComposing, setComposing] = useState(false);
  const draft: AppNodeActions['draft'] = async (_nodeId, { threadId, itemId, body }) => {
    setNode(held => held && { ...held, threads: itemId
      ? [...held.threads, { id: 'new-' + held.threads.length, item_id: itemId, messages: [], draft: body ?? '' }]
      : held.threads.map(thread => thread.id === threadId ? { ...thread, draft: body ?? undefined } : thread)
        .filter(thread => thread.messages.length || thread.draft) });
    return { status: 'saved' };
  };
  function open(next?: typeof views[number]) {
    setComposing(false);
    setView(next);
  }
  return (
    <Example component="CanvasThreads" summary="The comments on the items of a canvas. A reply waits as a draft for the next message.">
      {views.map(item => (
        <Button key={item.label} variant={view === item ? 'default' : 'outline'} aria-pressed={view === item} onClick={() => open(item)}>{item.label}</Button>
      ))}
      {node && view && (
        <div className="relative h-96 w-full overflow-hidden border border-edge bg-ink">
          <span className="block p-(--layout-lg) type-ui text-dialog-hint">Canvas</span>
          <CanvasThreads node={node} itemId={view.itemId} isSheet={view.isSheet} bottom={16} actions={{ draft, isReadOnly: false }}
            isComposing={isComposing} onCompose={setComposing} onOpen={itemId => open({ ...view, itemId })} onClose={() => open()} />
        </div>
      )}
    </Example>
  );
}
