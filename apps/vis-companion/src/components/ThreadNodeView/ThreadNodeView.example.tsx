import { useState } from 'react';
import { Example } from '@/design/Example';
import type { AppNodeActions } from '@/lib/ui/app-node-actions';
import type { ViewMessage } from '@/lib/wire.generated';
import { ThreadNodeView } from './ThreadNodeView';

export const group = 'Files and media';

const message: ViewMessage = {
  id: 'm1', author: { kind: 'agent' }, body: 'I moved the limit to one place.', created_at: 1_790_000_000,
};

export default function ThreadNodeViewExample() {
  const [reply, setReply] = useState<string | undefined>('Good. Add a test too.');
  const actions: AppNodeActions = {
    isReadOnly: false,
    draft: async (_node, { body }) => {
      setReply(body ?? undefined);
      return { status: 'saved' };
    },
  };
  return (
    <Example component="ThreadNodeView" summary="One discussion of an app, with the reply that waits to be sent.">
      <div className="w-full min-w-0 max-w-sm">
        <ThreadNodeView node={{ id: 'example-thread', type: 'thread', label: 'Retry limit', messages: [message], draft: reply }} actions={actions} />
      </div>
    </Example>
  );
}
