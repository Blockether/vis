import { useId, useRef, useState } from 'react';

import type { GatewayClient } from '../lib/gateway';
import { GatewayError, isCommandRequest } from '../lib/gateway';
import { hasPasteFence } from '../lib/paste';
import { useCommands } from '../lib/command-registry';
import type { QueuedTurn, QueuePausedInfo } from '../lib/types';
import { MOTION_KEY, useListMotion } from '../lib/list-motion';
import { CollapsibleTrigger } from './ui/collapsible';
import { CircleDashedIcon, ChevronIcon, PencilIcon, SendIcon, TrashIcon } from './icons';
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
   * the Send now buttons stay hidden: an unmarked row waits for the turn end as before.
   */
  running: boolean;
  moving?: boolean;
  onMove: (item: QueuedTurn, position: number) => void;
  /** Edit this row without changing its position. */
  onEdit: (item: QueuedTurn) => Promise<void>;
  onError: (message: string) => void;
};

/** Send now applies to plain messages only; a slash or bang command runs as its own turn. */
function canSendNow(item: QueuedTurn): boolean {
  return !isCommandRequest(item.request);
}

/**
 * Gateway-owned queued turns, including in-place edit, remove, Send now (send into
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
  // A moved row slides to its new place, so the eye can follow it. The rows have no
  // entry style: a move inserts the row node again, and that style faded it out and back.
  useListMotion(list, queued.map((item) => item.turnId));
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
              <CircleDashedIcon className="size-3.5 text-white" />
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
            className="touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain focus-visible:outline-2 focus-visible:outline-accent focus-visible:outline-offset-[-2px] max-h-[calc(4*2.25rem+2*var(--layout-sm))] mouse:max-h-[calc(4*1.75rem+2*var(--layout-sm))]"
          >
            <ul role="list" className="m-0 list-none py-(--layout-sm)">
              {queued.map((item, index) => {
                const isBusy = busyIds.has(item.turnId);
                const actionsDisabled = isBusy || moving || !!item.sending;
                const isMarked = item.deliver === 'next_iteration';
                const sendNow = running && canSendNow(item);
                return (
                  <li
                    key={item.turnId}
                    {...{ [MOTION_KEY]: item.turnId }}
                    className={`flex min-h-9 items-center gap-(--layout-md) py-(--layout-compact) pr-(--layout-gutter) hover:bg-hover/60 mouse:min-h-7 mouse:py-(--layout-hairline) transition-[opacity,background-color] duration-150 motion-reduce:transition-none ${canMove ? 'pl-(--layout-action-gutter)' : 'pl-(--layout-gutter)'}${isBusy ? ' opacity-50' : ''}`}
                  >
                    {canMove && (
                      <div className="flex shrink-0 items-center">
                        <Button
                          size="icon"
                          aria-label={`Move up queued message ${index + 1}`}
                          title="Move up"
                          variant="ghost"
                          className="size-6! mouse:size-5! after:content-none disabled:opacity-25"
                          disabled={moving || busyIds.size > 0 || !!item.sending || index === 0}
                          onClick={() => onMove(item, index)}
                        >
                          <ChevronIcon open className="size-3 rotate-180" />
                        </Button>
                        <Button
                          size="icon"
                          aria-label={`Move down queued message ${index + 1}`}
                          title="Move down"
                          variant="ghost"
                          className="size-6! mouse:size-5! after:content-none disabled:opacity-25"
                          disabled={moving || busyIds.size > 0 || !!item.sending || index === queued.length - 1}
                          onClick={() => onMove(item, index + 2)}
                        >
                          <ChevronIcon open className="size-3" />
                        </Button>
                      </div>
                    )}
                    {/* No row number: a person can move the rows, so the place is the order. */}
                    <div className="flex min-w-0 flex-1 items-baseline gap-(--layout-gap) face-app">
                      <span className="min-w-0 flex-1 truncate type-trace-detail text-white">
                        {hasPasteFence(item.preview) || (item.preview.includes('[IMAGE #') && item.attachments.length) ? (
                          <QueuedPreview item={item} client={client} sid={sid} />
                        ) : (
                          item.preview || item.attachments.map((attachment) => attachment.filename).join(', ') || '(empty)'
                        )}
                      </span>
                      {isMarked && (
                        <span className="shrink-0 type-caption text-accent-ink">next iter</span>
                      )}
                    </div>
                    <div className="ml-auto flex shrink-0 items-center icon-row">
                      {/* No boxes: the row gap spaces the icons. The trash leads, far from Send: a slip must not remove a message. */}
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
                        <TrashIcon className="size-3.5" />
                      </Button>
                      <Button
                        size="icon"
                        aria-label={`Edit queued message ${index + 1}`}
                        title="Edit queued message"
                        variant="outline"
                       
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
                        <PencilIcon className="size-3.5" />
                      </Button>
                      {/* Send sits at the row end, as in the composer, and far from the trash.
                          A command row keeps the empty place, so the columns do not move. */}
                      {sendNow ? (
                        <Button
                          size="icon"
                          aria-label={
                            isMarked
                              ? `Unsend queued message ${index + 1}`
                              : `Send queued message ${index + 1} now`
                          }
                          title={isMarked ? 'Keep for the turn end' : 'Send at the next step'}
                          variant={isMarked ? 'default' : 'outline'}
                         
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
                          <SendIcon className="size-3.5" />
                        </Button>
                      ) : (
                        running && <span aria-hidden="true" className="size-3.5 shrink-0" />
                      )}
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
