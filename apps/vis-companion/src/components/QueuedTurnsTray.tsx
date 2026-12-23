import { useId, useRef, useState } from 'react';

import type { GatewayClient } from '../lib/gateway';
import { GatewayError, isCommandRequest } from '../lib/gateway';
import { hasPasteFence } from '../lib/paste';
import { useCommands } from '../lib/command-registry';
import type { QueuedTurn, QueuePausedInfo } from '../lib/types';
import { GripVertical, Hourglass } from 'lucide-react';
import { useListReorder } from '../lib/use-list-reorder';
import { MOTION_KEY } from '../lib/list-motion';
import { CollapsibleTrigger } from './ui/collapsible';
import { ChevronIcon, CloseIcon } from './icons';
import { QueuedPreview } from './ChatContent';
import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';

type QueuedTurnsTrayProps = {
  client: GatewayClient;
  sid: string;
  queued: readonly QueuedTurn[];
  paused: QueuePausedInfo | null;
  /**
   * A turn is running, so a queued message has a next step to go into. Without one
   * the Steer now buttons stay hidden: an unmarked row waits for the turn end as before.
   */
  running: boolean;
  moving?: boolean;
  onMove: (item: QueuedTurn, position: number) => void;
  /** Edit this row without changing its position. */
  onEdit: (item: QueuedTurn) => Promise<void>;
  onError: (message: string) => void;
};

/** Steer now applies to plain messages only; a slash or bang command runs as its own turn. */
function canSendNow(item: QueuedTurn): boolean {
  return !isCommandRequest(item.request);
}

/**
 * Gateway-owned queued turns, including in-place edit, remove, Steer now (send into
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
}: QueuedTurnsTrayProps) {
  // The screen previews moves. Other actions wait for the gateway.
  const [busyIds, setBusyIds] = useState<ReadonlySet<string>>(() => new Set());
  const [resuming, setResuming] = useState(false);
  const [sendingAll, setSendingAll] = useState(false);
  const [editError, setEditError] = useState<{ turnId: string; message: string } | null>(null);
  const [open, setOpen] = useState(true);
  const listId = useId();
  const canMove = queued.length > 1;
  const markable = running ? queued.filter((item) => !item.sending && canSendNow(item)) : [];
  const unmarked = markable.filter((item) => item.deliver !== 'next_iteration');
  const list = useRef<HTMLDivElement>(null);
  const handle = useListReorder(list, queued.map(item => item.turnId),
    (from, to) => onMove(queued[from], to + 1), !open || moving || busyIds.size > 0 || queued.some(item => !!item.sending));
  const sendAllNow = () => {
    setSendingAll(true);
    void client
      .sendQueueNow(sid)
      .catch(report)
      .finally(() => setSendingAll(false));
  };
  // C-x q s and C-x q e run the same actions as the tray.
  useCommands({
    'queue-send-all-now': !sendingAll && unmarked.length > 0 && sendAllNow,
    'queue-edit': queued.length > 0 && (() => {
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

  return (
    <>
      {queued.length > 0 && (
        <div data-chip-frame className="@container overflow-clip border border-b-0 border-edge bg-panel">
          <div data-digest-row className={`relative flex h-[calc(var(--layout-header)-var(--layout-pixel))] items-center gap-(--layout-gap) px-(--layout-gutter) face-app type-team ${open ? 'border-b border-edge' : ''}`}>
            <CollapsibleTrigger variant="chronology" size="lg" inlineChevron open={open} onOpenChange={setOpen}
              aria-label={`Queued ${queued.length}`} aria-controls={listId} data-step-digest className="w-auto min-h-6 rhythm-trace after:absolute after:inset-0"
              tally={<span className="figures-table type-control-detail text-dialog-hint">{queued.length}</span>}>
              <Hourglass className="size-3.5 text-white" />
              <span className="text-code-duration">Queued</span>
            </CollapsibleTrigger>
            {paused && (
              <Button
                variant="ghost" size="icon"
                aria-label="Continue queue"
                title="Continue queue"
                disabled={resuming}
                className="relative ml-auto shrink-0 text-inherit disabled:opacity-50"
                onClick={() => {
                  setResuming(true);
                  void client.resumeQueue(sid).catch(report).finally(() => setResuming(false));
                }}
              >
                <ChevronIcon className="size-4" />
              </Button>
            )}
            {/* User decision: one markable row has its own button, so this one starts at two. */}
            {markable.length > 1 && (
              <Button
                variant="default"
                size="inline"
                title="Add all eligible messages to the running turn at its next step"
                disabled={sendingAll || unmarked.length === 0}
                className="relative ml-auto shrink-0"
                onClick={sendAllNow}
              >
                Steer all now
              </Button>
            )}
          </div>
          {/* Limit the tray to four rows and keep it from scrolling sideways. */}
          <div
            ref={list}
            id={listId}
            hidden={!open}
            role="region"
            aria-label="Queued messages"
            tabIndex={0}
            className="select-none touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain focus-visible:outline-2 focus-visible:outline-accent focus-visible:outline-offset-[-2px] max-h-[calc(4*2.25rem+2*var(--layout-sm))] mouse:max-h-[calc(4*1.75rem+2*var(--layout-sm))]"
          >
            <ul role="list" className="m-0 list-none py-(--layout-sm)">
              {queued.map((item, index) => {
                const isBusy = busyIds.has(item.turnId);
                const actionsDisabled = isBusy || moving || !!item.sending;
                const isMarked = item.deliver === 'next_iteration';
                const sendNow = running && canSendNow(item);
                const nextStep = isMarked && <span className="type-control-detail text-accent-ink">next iter</span>;
                const rich = hasPasteFence(item.preview) || (item.preview.includes('[IMAGE #') && item.attachments.length > 0);
                const editId = `${listId}-edit-${index}`;
                return (
                  <li
                    key={item.turnId}
                    {...{ [MOTION_KEY]: item.turnId }}
                    className={`relative flex min-h-9 items-center data-dragging:z-10 data-dragging:bg-hover gap-(--layout-md) pr-(--layout-gutter) hover:bg-hover/60 mouse:min-h-7 transition-[opacity,background-color] duration-150 motion-reduce:transition-none ${canMove ? 'pl-(--layout-action-gutter)' : 'pl-(--layout-gutter)'}${isBusy ? ' opacity-50' : ''}`}
                  >
                    {canMove && (
                      <Button
                        {...handle(index)}
                        nativeClick variant="ghost" size="icon"
                        aria-label={`Reorder queued message ${index + 1}`}
                        title="Drag to reorder or use the up and down arrow keys"
                        className="w-8! mouse:w-6! self-stretch! touch-none cursor-grab active:cursor-grabbing after:content-none text-dialog-hint hover:text-white disabled:opacity-50"
                      >
                        <GripVertical className="size-3.5" />
                      </Button>
                    )}
                    <div className="min-w-0 flex-1 face-app type-trace-detail has-[:focus-visible]:outline-2 has-[:focus-visible]:outline-accent">
                      <Button
                        id={editId}
                        aria-label={`Edit queued message ${index + 1}`}
                        title="Edit queued message"
                        variant="plain"
                        className={rich ? 'sr-only' : 'block w-full truncate text-left text-white enabled:hover:underline'}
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
                            })
                            .finally(() => markBusy(item.turnId, false));
                        }}
                      >
                        {!rich && (item.preview || item.attachments.map(file => file.filename).join(', ') || '(empty)')}
                      </Button>
                      {/* Preview chips keep their own buttons outside the edit button. */}
                      {rich && (
                        <label htmlFor={editId} className="block cursor-pointer truncate text-white [&_*]:select-none">
                          <QueuedPreview item={item} client={client} sid={sid} />
                        </label>
                      )}
                    </div>
                    <div className="ml-auto flex shrink-0 items-center gap-(--layout-xl)">
                      {sendNow ? (
                        <Button
                          variant={isMarked ? 'outline' : 'default'}
                          size="inline"
                          aria-label={
                            isMarked
                              ? `Undo steering, queued message ${index + 1}`
                              : `Steer now, queued message ${index + 1}`
                          }
                          title={isMarked ? 'Keep for the turn end' : 'Add this message to the running turn at its next step'}
                          className="whitespace-nowrap"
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
                          {nextStep || 'Steer now'}
                        </Button>
                      ) : nextStep}
                      <Button
                        size="icon"
                        aria-label={`Remove queued message ${index + 1}`}
                        title="Remove from the queue"
                        variant="remove"
                        disabled={actionsDisabled}
                        onClick={() => {
                          markBusy(item.turnId, true);
                          void client
                            .deleteQueuedTurn(sid, item.turnId)
                            .catch(report)
                            .finally(() => markBusy(item.turnId, false));
                        }}
                      >
                        <CloseIcon className="size-3.5" />
                      </Button>
                    </div>
                  </li>
                );
              })}
            </ul>
          </div>
          {editError && queued.some((row) => row.turnId === editError.turnId) && (
            <Alert variant="destructive">{editError.message}</Alert>
          )}
        </div>
      )}
    </>
  );
}
