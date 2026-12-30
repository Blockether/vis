import { useState } from 'react';
import { Example } from '@/design/Example';
import type { AppNodeActions } from '@/lib/ui/app-node-actions';
import type { ViewMessage, ViewThread } from '@/lib/wire.generated';
import { DiffNodeView } from './DiffNodeView';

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

export default function DiffNodeViewExample() {
  const [threads, setThreads] = useState<ViewThread[]>([
    { id: 't1', anchor: { path: 'src/retry.ts', side: 'new', line: 2 }, messages: [message] },
  ]);
  const actions: AppNodeActions = {
    isReadOnly: false,
    draft: async (_node, { threadId, anchor, body }) => {
      const draft = body ?? undefined;
      setThreads((old) => threadId
        ? old.map((thread) => thread.id === threadId ? { ...thread, draft } : thread).filter((thread) => thread.messages.length || thread.draft)
        : [...old, { id: `t${Date.now()}`, anchor, messages: [], draft }]);
      return { status: 'saved' };
    },
  };
  return (
    <Example component="DiffNodeView" summary="The changed files of a review. Press a line number to comment on it.">
      <div className="w-full min-w-0">
        <DiffNodeView node={{ id: 'example-diff', type: 'diff', patch, threads, old_revision: 'main', new_revision: 'working tree' }} actions={actions} />
      </div>
    </Example>
  );
}
