import { useState } from 'react';
import { Example } from '@/design/Example';
import type { LiveNodeOf } from '@/lib/live-view';
import type { ViewMessage, ViewThread } from '@/lib/wire.generated';
import { AppCommandMenu, DiffNodeView, ThreadNodeView, type AppNodeActions } from './AppNodes';

export const group = 'Files and media';

const patch = `diff --git a/src/retry.ts b/src/retry.ts
--- a/src/retry.ts
+++ b/src/retry.ts
@@ -1,5 +1,6 @@
 export async function retry(work: () => Promise<void>) {
-  for (let i = 0; i < 3; i++) {
+  const limit = 5;
+  for (let i = 0; i < limit; i++) {
     await work();
   }
 }
`;
const message: ViewMessage = {
  id: 'm1', author: { kind: 'agent' }, body: 'I moved the limit to one place.', created_at: 1_790_000_000,
};
const commands: LiveNodeOf<'menu'> = {
  id: 'more', type: 'menu', label: 'Review actions',
  children: [
    { id: 'refresh', type: 'button', label: 'Read again', icon: 'refresh', action: 'activate', variant: 'secondary', clicks: 0, is_disabled: false },
    { id: 'line', type: 'divider' },
    { id: 'drop', type: 'button', label: 'Discard', icon: 'trash', action: 'activate', variant: 'destructive', clicks: 0, is_disabled: false },
  ],
};

export default function AppNodesExample() {
  const [threads, setThreads] = useState<ViewThread[]>([
    { id: 't1', anchor: { path: 'src/retry.ts', side: 'new', line: 2 }, messages: [message] },
  ]);
  const [reply, setReply] = useState<string | undefined>('Good. Add a test too.');
  const [last, setLast] = useState('None');
  const review: AppNodeActions = {
    isReadOnly: false,
    draft: async (_node, { threadId, anchor, body }) => {
      const draft = body ?? undefined;
      setThreads(old => threadId
        ? old.map(thread => thread.id === threadId ? { ...thread, draft } : thread).filter(thread => thread.messages.length || thread.draft)
        : [...old, { id: `t${Date.now()}`, anchor, messages: [], draft }]);
      return { status: 'saved' };
    },
  };
  const answer: AppNodeActions = {
    isReadOnly: false,
    draft: async (_node, { body }) => {
      setReply(body ?? undefined);
      return { status: 'saved' };
    },
  };
  return (
    <Example component="AppNodes" summary="The review nodes of an app: a diff with comments, one discussion and a command menu.">
      <div className="w-full min-w-0">
        <DiffNodeView node={{ id: 'example-diff', type: 'diff', patch, threads, old_revision: 'main', new_revision: 'working tree' }} actions={review} />
      </div>
      <div className="w-full min-w-0 max-w-sm">
        <ThreadNodeView node={{ id: 'example-thread', type: 'thread', label: 'Retry limit', messages: [message], draft: reply }} actions={answer} />
      </div>
      <AppCommandMenu node={commands} isSettled={false} onActivate={setLast} />
      <span role="status" className="type-ui text-dialog-hint">Last: {last}</span>
    </Example>
  );
}
