import { useRef, useState } from 'react';

import type { GatewayClient } from '../lib/gateway';
import { GatewayError, isCommandRequest } from '../lib/gateway';
import { plainMarkdown } from '../lib/markdown-source';
import { hasPasteFence } from '../lib/paste';
import { useCommands } from '../lib/command-registry';
import type { QueuePausedMarker } from '../lib/wire.generated';
import type { QueuedTurn } from '../lib/types';
import { CornerDownRight, ListPlus } from 'lucide-react';
import { reorderRowClass, useListReorder } from '../lib/use-list-reorder';
import { MOTION_KEY } from '../lib/list-motion';
import { CollapsibleContent, CollapsibleTrigger } from './ui/collapsible';
import { CheckIcon, ChevronIcon, TrashIcon } from './icons';
import { QueuedPreview } from './ChatContent';
import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { cn } from '@/lib/utils';
import { FOOTER_TITLE } from './ui/classes';

type QueuedTurnsTrayProps = {
  client: GatewayClient;
  sid: string;
  queued: readonly QueuedTurn[];
  paused: QueuePausedMarker | null;
  /**
   * A turn is running, so a queued message has a next step to go into. Without one
   * the Steer buttons stay hidden: an unmarked row waits for the turn end as before.
   */
  running: boolean;
  moving?: boolean;
  onMove: (item: QueuedTurn, position: number) => void;
  /** Edit this row without changing its position. */
  onEdit: (item: QueuedTurn) => Promise<void>;
  onError: (message: string) => void;
  open: boolean;
  onOpenChange: (open: boolean) => void;
  listId: string;
  /** The running line holds the toggle, so a folded queue draws nothing here. */
  inPhaseLine?: boolean;
};

// iOS sends the mouse press after the tap, when the tap has already disabled the button. A disabled
// button swallows that press and the keyboard closes, so the press must reach the row behind it.
const PRESS_THROUGH = 'disabled:pointer-events-none';

// The icon of a row action. The invisible reach fills the row and meets the next icon halfway.
const ROW_ICON_CLASS = 'relative shrink-0 focus-visible:outline-2 focus-visible:outline-accent-edge disabled:opacity-50 '
  + `after:absolute after:-inset-2 after:content-[""] ${PRESS_THROUGH}`;

/** Steer applies to plain messages only; a slash or bang command runs as its own turn. */
function canSendNow(item: QueuedTurn): boolean {
  return !isCommandRequest(item.request);
}

/**
 * Send the whole queue into the running turn. User decision: one message has its own button, so this
 * one starts at two. The key C-x q s works while the control is out of view.
 */
export function SteerAll({ client, sid, queued, running, onError, isShown = true, className }:
  Pick<QueuedTurnsTrayProps, 'client' | 'sid' | 'queued' | 'running' | 'onError'> & { isShown?: boolean; className?: string }) {
  const [isSending, setSending] = useState(false);
  const markable = running && !client.isMember ? queued.filter((item) => !item.sending && canSendNow(item)) : [];
  const canSend = !isSending && markable.some((item) => item.deliver !== 'next_iteration');
  const send = () => {
    setSending(true);
    void client
      .sendQueueNow(sid)
      .catch((cause: unknown) => onError((cause as Error).message))
      .finally(() => setSending(false));
  };
  useCommands({ 'queue-send-all-now': canSend && send });
  if (!isShown || markable.length < 2) return null;
  return (
    <Button
      variant="plain"
      aria-label="Steer all"
      title="Steer all: add all eligible messages to the running turn at its next step"
      disabled={!canSend}
      // The reach ends where the reach of the queue control starts.
      className={cn('relative shrink-0 text-accent-ink enabled:hover:text-white focus-visible:outline-2 focus-visible:outline-accent-edge disabled:opacity-50 after:absolute after:-left-4 after:right-0 after:-inset-y-3 after:content-[""] mouse:after:-inset-y-1.5', PRESS_THROUGH, className)}
      onClick={send}
    >
      <CornerDownRight aria-hidden="true" className="size-(--vis-icon-row)" />
    </Button>
  );
}

/** The queue in the running line: its icon and name. The label has the count. It opens the list under the line. */
export function QueueToggle({ count, open, onOpenChange, listId }: {
  count: number;
  open: boolean;
  onOpenChange: (open: boolean) => void;
  listId: string;
}) {
  return (
    // The control keeps the height of the line and reaches past it for a finger.
    <CollapsibleTrigger variant="chronology" size="lg" hidesChevron open={open} onOpenChange={onOpenChange}
      aria-label={`Queued, ${count}`} aria-controls={listId} title={`Queued messages: ${count}`}
      className="relative w-auto min-h-0 mouse:min-h-0 shrink-0 text-accent-ink rhythm-trace after:absolute after:-inset-x-2 after:-inset-y-3 after:content-[''] mouse:after:-inset-y-1.5">
      <ListPlus aria-hidden="true" className="size-(--vis-icon-row)" />
      <span className={FOOTER_TITLE}>Queued</span>
    </CollapsibleTrigger>
  );
}

/**
 * Gateway-owned queued turns, including in-place edit, remove, Steer (send into
 * the running turn at its next step) and paused-queue recovery.
 */
export function QueuedTurnsTray({
  client,
  sid,
  queued,
  paused,
  running,
  moving = false,
  onMove,
  onEdit,
  onError,
  open,
  onOpenChange: setOpen,
  listId,
  inPhaseLine = false,
}: QueuedTurnsTrayProps) {
  // The screen previews moves. Other actions wait for the gateway.
  const [busyIds, setBusyIds] = useState<ReadonlySet<string>>(() => new Set());
  const [resuming, setResuming] = useState(false);
  const [editError, setEditError] = useState<{ turnId: string; message: string } | null>(null);
  // A guest sees the queue but cannot change it.
  const isReadOnly = client.isMember;
  const canMove = !isReadOnly && queued.length > 1;
  const list = useRef<HTMLDivElement>(null);
  const { row, rowKeys } = useListReorder(list, queued.map(item => item.turnId),
    (from, to) => onMove(queued[from], to + 1), !canMove || !open || moving || busyIds.size > 0 || queued.some(item => !!item.sending));
  useCommands({
    'queue-edit': !isReadOnly && queued.length > 0 && (() => {
      setOpen(true);
      requestAnimationFrame(() => list.current?.focus());
    }),
  });

  const markBusy = (turnId: string, busy: boolean) => {
    setBusyIds((current) => {
      const next = new Set(current);
      if (busy) next.add(turnId);
      else next.delete(turnId);
      return next;
    });
  };

  const report = (cause: unknown) => onError((cause as Error).message);

  const isShown = open || !inPhaseLine;
  const failedEdit = editError && queued.some((row) => row.turnId === editError.turnId) ? editError.message : null;

  return (
    <>
      {queued.length > 0 && (
        // The composer stays at the bottom of the window: the list grows up from it. The folded rows
        // stay mounted at zero height, so the closing motion shows and the pictures stay loaded.
        // With its own header, only the list folds. The key swaps the two forms without a motion.
        <CollapsibleContent key={inPhaseLine ? 'line' : 'header'} open={isShown} isKept growsUp hidden={false}>
        <div data-chip-frame className="@container overflow-clip border-b border-edge bg-panel sm:border sm:border-b-0 sm:border-field-edge">
          {!inPhaseLine && <div data-digest-row className={`relative flex footer-row-height items-center gap-(--layout-gap) edge-inner face-app type-team ${open ? 'border-b border-edge' : ''}`}>
            <CollapsibleTrigger variant="chronology" size="lg" inlineChevron open={open} onOpenChange={setOpen}
              aria-label="Queued" aria-controls={listId} data-step-digest className="w-auto min-h-6 rhythm-trace after:absolute after:inset-0">
              <ListPlus aria-hidden="true" className="size-(--vis-icon-row) text-white" />
              <span className={`${FOOTER_TITLE} text-code-duration`}>Queued</span>
            </CollapsibleTrigger>
            {paused && !isReadOnly && (
              <Button
                variant="ghost" size="icon"
                aria-label="Continue queue"
                title="Continue queue"
                disabled={resuming}
                className={cn('relative ml-auto shrink-0 text-inherit disabled:opacity-50', PRESS_THROUGH)}
                onClick={() => {
                  setResuming(true);
                  void client.resumeQueue(sid).catch(report).finally(() => setResuming(false));
                }}
              >
                <ChevronIcon className="size-(--vis-icon-action)" />
              </Button>
            )}
            <SteerAll client={client} sid={sid} queued={queued} running={running} onError={onError} className="ml-auto" />
          </div>}
          {/* Limit the tray to four rows and keep it from scrolling sideways. */}
          <CollapsibleContent open={open || inPhaseLine} isKept growsUp hidden={false}>
          <div
            ref={list}
            id={listId}
            role="region"
            aria-label="Queued messages"
            tabIndex={0}
            className="select-none touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain focus-visible:outline-2 focus-visible:outline-accent-edge focus-visible:outline-offset-[-2px] max-h-[calc(4*var(--layout-footer-height))]"
          >
            <ul role="list" className="m-0 list-none divide-y divide-edge">
              {queued.map((item, index) => {
                const isBusy = busyIds.has(item.turnId);
                const actionsDisabled = isBusy || moving || !!item.sending;
                const isMarked = item.deliver === 'next_iteration';
                const sendNow = running && canSendNow(item);
                const rich = hasPasteFence(item.preview) || (item.preview.includes('[IMAGE #') && item.attachments.length > 0);
                const editId = `${listId}-edit-${index}`;
                const label = plainMarkdown(item.preview) || item.attachments.map(file => file.filename).join(', ') || '(empty)';
                return (
                  <li
                    key={item.turnId}
                    {...{ [MOTION_KEY]: item.turnId }}
                    {...row(index)}
                    className={`${reorderRowClass} flex min-h-[calc(var(--layout-footer-height)-var(--layout-pixel))] items-center gap-(--layout-gap) edge-inner hover:bg-hover/60 transition-[opacity,background-color] duration-150 motion-reduce:transition-none${canMove ? ' cursor-grab data-dragging:cursor-grabbing' : ''}${isBusy ? ' opacity-50' : ''}`}
                  >
                    <div className="min-w-0 flex-1 face-app type-trace-copy has-[:focus-visible]:outline-2 has-[:focus-visible]:outline-accent-edge">
                      {isReadOnly ? !rich && <span className="block truncate text-white">{label}</span> : <Button
                        {...(canMove && rowKeys(index))}
                        id={editId}
                        aria-label={`Edit queued message ${index + 1}`}
                        title={canMove ? 'Edit queued message. Drag, or use the up and down arrow keys, to reorder' : 'Edit queued message'}
                        variant="plain"
                        className={cn(PRESS_THROUGH, rich ? 'sr-only' : 'block w-full truncate text-left text-white enabled:hover:underline focus-visible:outline-none')}
                        disabled={actionsDisabled}
                        onClick={() => {
                          markBusy(item.turnId, true);
                          setEditError(null);
                          void onEdit(item)
                            .catch((cause: unknown) => {
                              const message = cause instanceof GatewayError && cause.status === 400
                                && cause.message === 'request, deliver or queue_position is required'
                                ? 'Update Vis on the machine running this session to edit queued messages.'
                                : (cause as Error).message;
                              setEditError({ turnId: item.turnId, message });
                              // The error stands under the rows, so a folded queue opens to show it.
                              setOpen(true);
                            })
                            .finally(() => markBusy(item.turnId, false));
                        }}
                      >
                        {!rich && label}
                      </Button>}
                      {/* Preview chips keep their own buttons outside the edit button. */}
                      {rich && (
                        <label htmlFor={isReadOnly ? undefined : editId} className="block cursor-pointer truncate text-white [&_*]:select-none">
                          <QueuedPreview item={item} client={client} sid={sid} />
                        </label>
                      )}
                    </div>
                    {/* User decision: rows as low as the running line, with its icon size. */}
                    {!isReadOnly && <div data-reorder-ignore className="flex shrink-0 items-center gap-(--layout-lg)">
                      {sendNow ? (
                        <Button
                          variant="plain"
                          aria-label={
                            isMarked
                              ? `Undo steering, queued message ${index + 1}`
                              : `Steer, queued message ${index + 1}`
                          }
                          title={isMarked ? 'Keep for the turn end' : 'Steer: add this message to the running turn at its next step'}
                          className={cn(ROW_ICON_CLASS, isMarked ? 'text-ok-ink' : 'text-accent-ink')}
                          disabled={actionsDisabled}
                          onClick={() => {
                            const deliver = isMarked ? 'turn_end' : 'next_iteration';
                            markBusy(item.turnId, true);
                            void client
                              .markQueuedTurn(sid, item.turnId, deliver)
                              .catch(report)
                              .finally(() => markBusy(item.turnId, false));
                          }}
                        >
                          {isMarked ? <CheckIcon className="size-(--vis-icon-row)" /> : <CornerDownRight aria-hidden="true" className="size-(--vis-icon-row)" />}
                        </Button>
                      ) : null}
                      <Button
                        aria-label={`Delete queued message ${index + 1}`}
                        title="Delete queued message"
                        variant="plain"
                        className={cn(ROW_ICON_CLASS, 'text-dialog-hint enabled:hover:text-err-ink')}
                        disabled={actionsDisabled}
                        onClick={() => {
                          markBusy(item.turnId, true);
                          void client
                            .deleteQueuedTurn(sid, item.turnId)
                            .catch(report)
                            .finally(() => markBusy(item.turnId, false));
                        }}
                      >
                        <TrashIcon className="size-(--vis-icon-row)" />
                      </Button>
                    </div>}
                  </li>
                );
              })}
            </ul>
          </div>
          </CollapsibleContent>
          {failedEdit && <Alert variant="destructive">{failedEdit}</Alert>}
        </div>
        </CollapsibleContent>
      )}
    </>
  );
}
