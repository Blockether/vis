import { useState } from 'react';
import type { AppActionStatus } from '@/lib/app-actions';
import { type LiveNodeOf } from '@/lib/live-view';
import { Button } from '@/components/Button/Button';
import { ActionStatus } from '@/components/ActionStatus/ActionStatus';
import { DraftEditor } from '@/components/DraftEditor/DraftEditor';
import { useReviewState } from '@/lib/review-memory';
import type { ViewMessage, ViewThread } from '@/lib/wire.generated';
import { type AppNodeActions } from '@/lib/ui/app-node-actions';

function authorWord(message: ViewMessage): string {
  if (message.author.name) return message.author.name;
  return { human: 'Human', agent: 'Agent', extension: 'Extension' }[message.author.kind];
}

interface MessagesProps {
  messages: readonly ViewMessage[];
}

function Messages({ messages }: MessagesProps) {
  if (messages.length === 0) return null;
  return (
    <ol className="space-y-(--layout-sm)">
      {messages.map((message) => (
        <li key={message.id} className="min-w-0" data-message-id={message.id}>
          <span className="block face-app type-detail emphasis-strong text-dialog-foreground">
            {authorWord(message)}
          </span>
          <p className="whitespace-pre-wrap face-app type-copy text-white [overflow-wrap:anywhere]">
            {message.body}
          </p>
        </li>
      ))}
    </ol>
  );
}

function ThreadDraft({ draft, isFinding, label }: { draft: string; isFinding: boolean; label?: string }) {
  return (
    <div className="min-w-0">
      <span className="block face-app type-detail text-dialog-hint">
        {label ?? (isFinding ? 'In the next message' : 'Comment · in the next message')}
      </span>
      {draft !== '' && (
        <p className="whitespace-pre-wrap face-app type-copy text-dialog-foreground [overflow-wrap:anywhere]">
          {draft}
        </p>
      )}
    </div>
  );
}

interface ThreadBlockProps {
  thread: ViewThread;
  nodeId: string;
  actions?: AppNodeActions;
  title?: string;
}

/**
 * One thread. A thread without messages is a comment of the human, and the next
 * message of the session adds its draft. A thread with messages is a finding: its
 * messages stay as text, and "Add to message" adds them, with an optional note.
 */
function ThreadActions({ nodeId, thread, actions, isAdded, isFinding, onEdit }: ThreadBlockProps & {
  isAdded: boolean;
  isFinding: boolean;
  onEdit: () => void;
}) {
  const [status, setStatus] = useState<AppActionStatus>('idle');
  const remove = async () => {
    if (!actions) return;
    setStatus('saving');
    const result = await actions.draft(nodeId, { threadId: thread.id, body: null });
    setStatus(result.status === 'saved' ? 'idle' : result.status);
  };
  return (
    <div className="flex flex-wrap items-center gap-(--layout-gap)">
      <Button variant="outline" size="sm" onClick={onEdit}>
        {!isAdded ? 'Add to message' : isFinding ? 'Edit note' : 'Edit'}
      </Button>
      {isAdded && (
        <Button
          variant="outline"
          size="sm"
          disabled={status === 'saving'}
          onClick={() => void remove()}
        >
          Remove
        </Button>
      )}
      <ActionStatus status={status} />
    </div>
  );
}

export function ThreadBlock({ thread, nodeId, actions, title }: ThreadBlockProps) {
  const [isEditing, setEditing] = useReviewState(`${nodeId}:${thread.id}:editing`, false);
  const isFinding = thread.messages.length > 0;
  const isAdded = thread.draft !== undefined;
  const draft = thread.draft ?? '';
  const canEdit = Boolean(actions) && !actions?.isReadOnly;
  return (
    <section
      className="comment-panel space-y-(--layout-sm)"
      aria-label={title ?? 'Thread'}
      data-thread-id={thread.id}
    >
      <Messages messages={thread.messages} />
      {isAdded && !isEditing && <ThreadDraft draft={draft} isFinding={isFinding} label={actions?.draftLabel?.(thread.id)} />}
      {isEditing && actions ? (
        <DraftEditor
          memoryId={`${nodeId}:${thread.id}:${draft}`}
          label={isFinding ? 'Note' : 'Edit comment'}
          saved={draft}
          placeholder={isFinding ? 'Add a note (optional)…' : undefined}
          submitLabel={isFinding && !isAdded ? 'Add to message' : 'Save'}
          isBlankAllowed={isFinding}
          onSave={(body) => actions.draft(nodeId, { threadId: thread.id, body })}
          onClose={() => setEditing(false)}
        />
      ) : (
        canEdit && (
          <ThreadActions {...{ nodeId, thread, actions, isAdded, isFinding }} onEdit={() => setEditing(true)} />
        )
      )}
    </section>
  );
}

interface ThreadNodeViewProps {
  node: LiveNodeOf<'thread'>;
  actions?: AppNodeActions;
}

/** A thread node: one discussion. */
export function ThreadNodeView({ node, actions }: ThreadNodeViewProps) {
  const thread: ViewThread = {
    id: node.id,
    messages: node.messages,
    ...(node.draft === undefined ? {} : { draft: node.draft }),
  };
  return (
    <div className="min-w-0">
      <ThreadBlock thread={thread} nodeId={node.id} actions={actions} title={node.label} />
    </div>
  );
}
