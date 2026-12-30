/**
 * The discussions of a live `canvas`: the threads on one item, or on the whole board.
 * A thread is a column of messages on one line. A person writes a comment or a reply
 * as a draft, and the next message of the session takes each saved draft. Without an
 * app the threads are read only.
 */

import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { ReviewMemoryContext } from '@/lib/review-memory';

import type { AppActionStatus } from '@/lib/app-actions';
import viewSchema from '../../../../../contract/schema/view.json';
import type { LiveCanvasCard, LiveNodeOf } from '@/lib/live-view';
import type { ViewMessage, ViewThread } from '@/lib/wire.generated';
import type { AppNodeActions } from '@/lib/ui/app-node-actions';
import { ActionStatus } from '@/components/ActionStatus/ActionStatus';
import { DraftEditor } from '@/components/DraftEditor/DraftEditor';
import { AppIcon, CheckIcon, PencilIcon, PlusIcon, TrashIcon } from '@/components/Icons/Icons';
import { Button, CloseButton } from '@/components/Button/Button';

const draftLimit = viewSchema.$defs.component.oneOf
  .find((branch) => branch.properties.type?.const === 'canvas')
  ?.properties.threads?.items?.allOf?.find((part) => part.properties?.draft)
  ?.properties?.draft?.maxLength;
if (draftLimit === undefined) throw new Error('view.json has no canvas draft limit');

/** The first letters of the first two words of a name. */
function initials(name: string): string {
  return name
    .split(/\s+/)
    .filter(Boolean)
    .slice(0, 2)
    .map((word) => [...word][0]?.toUpperCase() ?? '')
    .join('');
}

const KIND_WORD: Record<ViewMessage['author']['kind'], string> = {
  human: 'Human',
  agent: 'Agent',
  extension: 'Extension',
};

/** The mark of each kind of author. The kind also stands in words next to the name. */
const KIND_FACE: Record<ViewMessage['author']['kind'], string> = {
  human: 'bg-accent text-accent-foreground',
  agent: 'bg-dialog-title text-dialog-title-foreground',
  extension: 'border border-edge-strong text-dialog-foreground',
};

const STAMP = new Intl.DateTimeFormat(undefined, {
  month: 'short',
  day: 'numeric',
  hour: '2-digit',
  minute: '2-digit',
});

/** One row of a thread: the mark of the author on the line of the thread, then the words. */
function Row({
  face,
  letters,
  isLast,
  children,
}: {
  face: string;
  letters: string;
  isLast: boolean;
  children: ReactNode;
}) {
  return (
    <li className="relative flex min-w-0 gap-(--layout-gap) pb-(--layout-md) last:pb-0">
      {!isLast && <span aria-hidden="true" className="absolute bottom-0 left-[9px] top-5 w-px bg-edge-strong" />}
      <span
        aria-hidden="true"
        className={`relative flex size-5 shrink-0 items-center justify-center face-app type-media-caption emphasis-strong ${face}`}
      >
        {letters}
      </span>
      <div className="min-w-0 flex-1">{children}</div>
    </li>
  );
}

function Message({ message, isLast }: { message: ViewMessage; isLast: boolean }) {
  const kind = KIND_WORD[message.author.kind];
  const name = message.author.name ?? kind;
  return (
    <Row face={KIND_FACE[message.author.kind]} letters={initials(name)} isLast={isLast}>
      <div className="flex min-w-0 items-baseline gap-(--layout-compact)" data-message-id={message.id}>
        <span className="min-w-0 truncate face-app type-media-detail emphasis-strong text-dialog-foreground">{name}</span>
        <span className="shrink-0 face-app type-media-caption text-dialog-hint">
          {message.author.name ? `${kind.toLowerCase()} · ` : ''}
          <time dateTime={new Date(message.created_at).toISOString()}>
            {STAMP.format(message.created_at)}
          </time>
        </span>
      </div>
      <p className="whitespace-pre-wrap face-app type-media-detail text-white [overflow-wrap:anywhere]">
        {message.body}
      </p>
    </Row>
  );
}

/** One thread: its messages, the saved draft of the person, and the reply control. */
function useThreadDraft(thread: ViewThread, nodeId: string, actions?: AppNodeActions) {
  const [edit, setEdit] = useState<{ seq?: number; draft?: string } | null>(null);
  const [conflictSeq, setConflictSeq] = useState<number | null>(null);
  const [status, setStatus] = useState<AppActionStatus>('idle');
  const canEdit = Boolean(actions) && !actions?.isReadOnly;
  const draft = thread.draft;
  const hasDraft = draft !== undefined;
  const count = thread.messages.length;
  // A blank reply adds the messages without a note.
  const canRetry = conflictSeq !== null && actions?.baseSeq !== undefined && actions.baseSeq >= conflictSeq;
  const draftChanged = edit !== null && draft !== edit.draft;
  const save = (body: string | null, baseSeq?: number) => {
    const target = { threadId: thread.id, body: body === '' && count === 0 ? null : body };
    return baseSeq === undefined ? actions!.draft(nodeId, target) : actions!.draft(nodeId, target, baseSeq);
  };
  const saveEdit = async (body: string) => {
    const base = canRetry ? actions?.baseSeq : edit?.seq;
    if (canRetry) {
      setConflictSeq(null);
      setEdit((held) => held && { ...held, seq: base });
    }
    const result = await save(body, base);
    if (result.status === 'conflict') setConflictSeq(result.seq ?? (base ?? 0) + 1);
    return result;
  };
  const remove = async () => {
    setStatus('saving');
    const result = await save(null, actions?.baseSeq);
    setStatus(result.status === 'saved' ? 'idle' : result.status);
  };
  return { edit, setEdit, status, canEdit, draft, hasDraft, count, draftChanged, canRetry, setConflictSeq, saveEdit, remove };
}

function ThreadMessages({ thread, isEditing }: { thread: ViewThread; isEditing: boolean }) {
  const count = thread.messages.length;
  const draft = thread.draft;
  const hasDraft = draft !== undefined;
  return (
    <>
      {thread.is_resolved && (
        <p className="flex items-center gap-(--layout-compact) border-b border-edge px-(--layout-control) py-(--layout-xs) face-app type-media-caption emphasis-strong text-ok">
          <CheckIcon className="size-(--icon-mark)" />
          Resolved
        </p>
      )}
      <ol className={`px-(--layout-control) py-(--layout-control) ${thread.is_resolved ? 'opacity-(--secondary-opacity)' : ''}`}>
        {thread.messages.map((message, at) => (
          <Message key={message.id} message={message} isLast={at === count - 1 && !hasDraft} />
        ))}
        {hasDraft && !isEditing && (
          <Row face="border border-dashed border-accent-edge text-accent-ink" letters="Y" isLast>
            <div className="flex min-w-0 items-baseline gap-(--layout-compact)">
              <span className="face-app type-media-detail emphasis-strong text-dialog-foreground">You</span>
              <span className="min-w-0 truncate face-app type-media-caption text-dialog-hint">
                {draft === '' ? 'In the next message' : 'draft · in the next message'}
              </span>
            </div>
            {draft !== '' && (
              <p className="whitespace-pre-wrap face-app type-media-detail text-dialog-foreground [overflow-wrap:anywhere]">
                {draft}
              </p>
            )}
          </Row>
        )}
      </ol>
    </>
  );
}

function DraftConflict({ draft }: { draft?: string }) {
  return (
    <div role="status" className="mb-(--layout-sm) break-words face-app type-media-detail text-dialog-foreground">
      <p>{draft === undefined ? 'The saved draft was removed.' : 'The saved draft changed:'}</p>
      {draft !== undefined && <p className="whitespace-pre-wrap">{draft || 'No note'}</p>}
    </div>
  );
}

function Thread({
  thread,
  nodeId,
  actions,
}: {
  thread: ViewThread;
  nodeId: string;
  actions?: AppNodeActions;
}) {
  const { edit, setEdit, status, canEdit, draft, hasDraft, count, draftChanged, canRetry, setConflictSeq, saveEdit, remove } = useThreadDraft(thread, nodeId, actions);
  const isEditing = edit !== null;
  return (
    <section
      aria-label={`Thread, ${count} ${count === 1 ? 'message' : 'messages'}${thread.is_resolved ? ', resolved' : ''}`}
      data-thread-id={thread.id}
      className="min-w-0 border border-edge bg-panel-2"
    >
      <ThreadMessages {...{ thread, isEditing }} />
      {canEdit && (
        <div className={`border-t border-edge ${isEditing ? 'px-(--layout-control) py-(--layout-sm)' : 'px-(--layout-xs) py-(--layout-hairline)'}`}>
          {isEditing ? (
            <>
              {draftChanged && (
                <DraftConflict draft={draft} />
              )}
              <ReviewMemoryContext.Provider value={null}>
                <DraftEditor
                  memoryId={`${nodeId}:${thread.id}`}
                  label={count > 0 ? 'Reply' : 'Edit comment'}
                  saved={edit.draft ?? ''}
                  placeholder={count > 0 ? 'Add a note (optional)…' : undefined}
                  isBlankAllowed={count > 0}
                  maxLength={draftLimit}
                  showFailureReason
                  canRetryConflict={canRetry}
                  onSave={saveEdit}
                  onClose={() => setEdit(null)}
                />
              </ReviewMemoryContext.Provider>
            </>
          ) : (
            <ThreadActions {...{ hasDraft, setConflictSeq, setEdit, actions, draft, status, remove }} />
          )}
        </div>
      )}
    </section>
  );
}

/** The threads of one item, and the control that starts a new one. */
function ItemThreads({
  node,
  item,
  threads,
  actions,
  isComposing,
  onCompose,
}: {
  node: LiveNodeOf<'canvas'>;
  item: LiveCanvasCard;
  threads: ViewThread[];
  actions?: AppNodeActions;
  isComposing: boolean;
  onCompose: (isOpen: boolean) => void;
}) {
  const canEdit = Boolean(actions) && !actions?.isReadOnly;
  return (
    <div className="min-w-0 space-y-(--layout-sm)">
      {threads.map((thread) => (
        <Thread key={thread.id} thread={thread} nodeId={node.id} actions={actions} />
      ))}
      {threads.length === 0 && !isComposing && (
        <p className="face-app type-media-detail text-dialog-hint">No comments on this item.</p>
      )}
      {canEdit &&
        (isComposing ? (
          <DraftEditor
            memoryId={`${node.id}:${item.id}:new`}
            label={`Comment on ${item.title}`}
            saved=""
            submitLabel="Comment"
            maxLength={draftLimit}
            showFailureReason
            onSave={(body) => actions!.draft(node.id, { itemId: item.id, body })}
            onClose={() => onCompose(false)}
          />
        ) : (
          <Button
            size="icon"
            variant="outline"
            aria-label={threads.length > 0 ? 'New thread' : 'Comment'}
            title={threads.length > 0 ? 'New thread' : 'Comment'}
            onClick={() => onCompose(true)}
          >
            <PlusIcon />
          </Button>
        ))}
    </div>
  );
}

function threadItems(node: LiveNodeOf<'canvas'>, itemId: string | null) {
  const item = itemId === null ? undefined : node.cards.find((card) => card.id === itemId);
  const byItem = new Map<string, ViewThread[]>();
  for (const thread of node.threads) {
    const held = byItem.get(thread.item_id ?? '');
    if (held) held.push(thread);
    else byItem.set(thread.item_id ?? '', [thread]);
  }
  // The board order of the items is the order of the list.
  const talked = node.cards.filter((card) => byItem.has(card.id));
  return { item, talked, byItem };
}

/**
 * The panel of the discussions. `itemId` names one item; without it the panel lists
 * the threads of the whole board under the title of each item.
 */
export function CanvasThreads({
  node,
  itemId,
  isSheet,
  bottom,
  isComposing,
  actions,
  onCompose,
  onOpen,
  onClose,
}: {
  node: LiveNodeOf<'canvas'>;
  itemId: string | null;
  /** A narrow board shows the panel as a sheet over its lower part. */
  isSheet: boolean;
  bottom: number;
  /** The editor of a new thread is open. */
  isComposing: boolean;
  actions?: AppNodeActions;
  onCompose: (isOpen: boolean) => void;
  /** Shows one item and its threads, or the whole board with null. */
  onOpen: (itemId: string | null) => void;
  onClose: () => void;
}) {
  const { item, talked, byItem } = threadItems(node, itemId);
  const title = item ? item.title : 'Comments';
  const panel = useRef<HTMLElement>(null);
  // Move focus before a narrow sheet makes the background inert.
  useLayoutEffect(() => {
    const node = panel.current;
    if (node && !node.contains(node.ownerDocument.activeElement)) {
      node.querySelector<HTMLElement>('[aria-label="Close comments"]')?.focus({ preventScroll: true });
    }
  }, [itemId, isSheet]);
  useLayoutEffect(() => {
    const node = panel.current;
    if (!node || !isSheet) return;
    const behind: Element[] = [];
    for (let branch: Element = node; branch.parentElement; branch = branch.parentElement) {
      for (const sibling of branch.parentElement.children) {
        if (sibling === branch || sibling.hasAttribute('inert')) continue;
        sibling.setAttribute('inert', '');
        behind.push(sibling);
      }
      if (branch.parentElement === node.ownerDocument.body) break;
    }
    return () => behind.forEach((other) => other.removeAttribute('inert'));
  }, [isSheet]);
  return (
    <section
      ref={panel}
      role={isSheet ? 'dialog' : undefined}
      aria-modal={isSheet || undefined}
      data-canvas-control=""
      data-canvas-threads={itemId ?? ''}
      aria-label={item ? `Comments on ${item.title}` : 'Comments on the board'}
      className={`absolute z-20 flex cursor-default select-text flex-col border border-dialog-edge bg-panel text-left shadow-float ${
        isSheet ? 'inset-x-2 max-h-[62%]' : 'right-2 top-2 w-80 max-w-[calc(100%-1rem)]'
      }`}
      style={{ bottom, maxHeight: isSheet ? `min(62%, calc(100% - ${bottom + 8}px))` : undefined }}
      onKeyDown={(event) => {
        if (event.nativeEvent.isComposing) return;
        if (event.key === 'Escape') {
          event.preventDefault();
          event.stopPropagation();
          onClose();
        } else if (isSheet && event.key === 'Tab') {
          const tabs = Array.from(event.currentTarget.querySelectorAll<HTMLElement>(
            'button:enabled, a[href], textarea:enabled, input:enabled, select:enabled, [tabindex]:not([tabindex="-1"])',
          )).filter((control) => control.getClientRects().length && getComputedStyle(control).visibility === 'visible');
          const at = tabs.indexOf(event.currentTarget.ownerDocument.activeElement as HTMLElement);
          const edge = event.shiftKey ? at <= 0 : at === -1 || at === tabs.length - 1;
          if (edge) {
            event.preventDefault();
            (event.shiftKey ? tabs.at(-1) : tabs[0])?.focus();
          }
        }
      }}
    >
      <header className="flex min-w-0 shrink-0 items-center gap-(--layout-gap) border-b border-edge-strong px-(--layout-gutter) py-(--layout-xs)">
        <AppIcon name="chat" className="size-(--icon-row) shrink-0 text-dialog-hint" />
        <h3 className="min-w-0 flex-1 truncate face-app type-media-detail emphasis-strong text-dialog-foreground">{title}</h3>
        {item && node.threads.length > (byItem.get(item.id)?.length ?? 0) && (
          <Button variant="ghost" size="sm" onClick={() => onOpen(null)}>
            All
          </Button>
        )}
        <CloseButton aria-label="Close comments" size="sm" onClick={onClose} />
      </header>
      <div className="min-h-0 flex-1 space-y-(--layout-md) overflow-y-auto overscroll-contain px-(--layout-md) py-(--layout-control)">
        {item ? (
          <ItemThreads
            node={node}
            item={item}
            threads={byItem.get(item.id) ?? []}
            actions={actions}
            isComposing={isComposing}
            onCompose={onCompose}
          />
        ) : talked.length === 0 ? (
          <p className="face-app type-media-detail text-dialog-hint">No comments on this board.</p>
        ) : (
          talked.map((card) => (
            <div key={card.id} className="min-w-0 space-y-(--layout-compact)">
              <Button variant="ghost" size="sm" className="max-w-full" onClick={() => onOpen(card.id)}>
                <span className="truncate">{card.title}</span>
              </Button>
              {(byItem.get(card.id) ?? []).map((thread) => (
                <Thread key={thread.id} thread={thread} nodeId={node.id} actions={actions} />
              ))}
            </div>
          ))
        )}
      </div>
    </section>
  );
}

function ThreadActions({ hasDraft, setConflictSeq, setEdit, actions, draft, status, remove }: {
  hasDraft: boolean;
  setConflictSeq: React.Dispatch<React.SetStateAction<number | null>>;
  setEdit: React.Dispatch<React.SetStateAction<{ seq?: number; draft?: string; } | null>>;
  actions: AppNodeActions | undefined;
  draft: string | undefined;
  status: "idle" | "saving" | "saved" | "offline" | "conflict" | "stale" | "closed" | "invalid" | "unbound" | "disconnected" | "failed";
  remove: () => Promise<void>;
}) {
  return (
    <div className="flex items-center icon-row">
      <Button
        size="icon"
        variant="outline"
        aria-label={hasDraft ? 'Edit' : 'Reply'}
        title={hasDraft ? 'Edit' : 'Reply'}
        onClick={() => {
          setConflictSeq(null);
          setEdit({ seq: actions?.baseSeq, draft });
        }}
      >
        <PencilIcon />
      </Button>
      {hasDraft && (
        <Button
          size="icon"
          variant="remove"
          aria-label="Remove"
          title="Remove"
          disabled={status === 'saving'}
          onClick={() => void remove()}
        >
          <TrashIcon />
        </Button>
      )}
      <ActionStatus status={status} />
    </div>
  );
}
