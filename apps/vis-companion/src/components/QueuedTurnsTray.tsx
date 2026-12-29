import { type ComponentProps, useRef, useState } from 'react';

import type { GatewayClient } from '../lib/gateway';
import { GatewayError, isCommandRequest } from '../lib/gateway';
import { plainMarkdown } from '../lib/markdown-source';
import { hasPasteFence } from '../lib/paste';
import { useCommands } from '../lib/command-registry';
import type { QueuePausedMarker } from '../lib/wire.generated';
import type { QueuedTurn } from '../lib/types';
import { ListPlus } from 'lucide-react';
import { dropMarkClass, reorderRowClass, useListReorder } from '../lib/use-list-reorder';
import { MOTION_KEY } from '../lib/list-motion';
import { CollapsibleContent, CollapsibleTrigger } from './ui/collapsible';
import { ChevronIcon, TrashIcon } from './icons';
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
   * the steer line stays hidden: each row waits for the turn end.
   */
  running: boolean;
  moving?: boolean;
  /** Move this row, with its new delivery mode when it crossed the steer line. */
  onMove: (item: QueuedTurn, position: number, deliver?: QueuedTurn['deliver']) => void;
  /** Send exactly these rows into the running turn at its next step. */
  onSteer: (ids: readonly string[]) => void;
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
const ROW_ICON_CLASS = 'relative shrink-0 focus-visible:outline-(length:--vis-focus-width) focus-visible:outline-accent-edge disabled:opacity-(--vis-disabled-item-opacity) '
  + `after:absolute after:-inset-2 after:content-[""] ${PRESS_THROUGH}`;

/** Steer applies to plain messages only; a slash or bang command runs as its own turn. */
function canSteer(item: QueuedTurn): boolean {
  return !isCommandRequest(item.request);
}

/** The key of the steer line among the rows. */
const STEER_LINE = 'steer-line';

/** The 1-based place of `item` in the shared queue, next to its new neighbour `before` or `after` in the list. */
function queuePlace(queued: readonly QueuedTurn[], item: QueuedTurn, before?: QueuedTurn, after?: QueuedTurn): number {
  const rest = queued.filter((row) => row !== item);
  if (before) return rest.indexOf(before) + 2;
  return after ? rest.indexOf(after) + 1 : queued.indexOf(item) + 1;
}

/**
 * The line between the messages that go into the running turn at its next step and the ones that
 * wait for its end. User decision: one line to pull, not a button on each message.
 */
function SteerLine({ count, total, ...keys }: { count: number; total: number } & ComponentProps<'div'>) {
  const text = count ? 'Steer above, after the turn below' : 'Pull down to steer';
  return (
    <div
      {...keys}
      role="slider"
      tabIndex={0}
      aria-label="Messages to steer into the running turn"
      aria-orientation="vertical"
      aria-valuemin={0}
      aria-valuemax={total}
      aria-valuenow={count}
      aria-valuetext={count ? `${count} of ${total} at the next step` : 'None'}
      className="flex min-w-0 flex-1 items-center gap-(--layout-gap) face-app type-trace-copy text-accent-ink before:h-0.5 before:w-(--layout-gutter) before:shrink-0 before:bg-accent-ink before:content-[''] after:h-0.5 after:min-w-0 after:flex-1 after:bg-accent-ink after:content-[''] focus-visible:outline-(length:--vis-focus-width) focus-visible:outline-accent-edge"
    >
      <span className="truncate">{text}</span>
    </div>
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
 * Gateway-owned queued turns, including in-place edit, remove, order, the steer line and
 * paused-queue recovery.
 */
export function QueuedTurnsTray({
  client,
  sid,
  queued,
  paused,
  running,
  moving = false,
  onMove,
  onSteer,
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
  const steerable = running && !isReadOnly ? queued.filter((item) => !item.sending && canSteer(item)) : [];
  const isSteering = steerable.length > 0;
  // The steered rows stand above the line. Both sides keep the order of the shared queue.
  const steered = isSteering ? queued.filter((item) => item.deliver === 'next_iteration') : [];
  const rows = [...steered, ...queued.filter((item) => !steered.includes(item))];
  // User decision: one message has nothing to divide, so it has the word Steer and no line.
  const entries: (QueuedTurn | null)[] = isSteering && queued.length > 1 ? [...steered, null, ...rows.slice(steered.length)] : rows;
  const canMove = !isReadOnly && entries.length > 1;
  const list = useRef<HTMLDivElement>(null);
  const reorder = (from: number, to: number) => {
    const next = entries.filter((_, index) => index !== from);
    const item = entries[from];
    next.splice(to, 0, item);
    const line = next.indexOf(null);
    const above = next.slice(0, Math.max(line, 0)).filter((row) => row !== null);
    if (!item) {
      onSteer(above.filter(canSteer).map((row) => row.turnId));
      return;
    }
    const below = next.slice(line + 1).filter((row) => row !== null);
    // A command cannot join the running turn, so it stops right under the line.
    const isAbove = above.includes(item) && canSteer(item);
    const side = isAbove ? above : below.includes(item) ? below : [item, ...below];
    const at = side.indexOf(item);
    const deliver = isAbove ? 'next_iteration' : 'turn_end';
    const isCrossing = isSteering && deliver !== (item.deliver ?? 'turn_end');
    const place = queuePlace(queued, item, side[at - 1], side[at + 1]);
    if (isCrossing) onMove(item, place, deliver);
    else if (place !== queued.indexOf(item) + 1) onMove(item, place);
  };
  const isLocked = moving || busyIds.size > 0 || queued.some((item) => !!item.sending);
  const { row, rowKeys } = useListReorder(list, entries.map((item) => item?.turnId ?? STEER_LINE), reorder,
    !canMove || !open || isLocked);
  useCommands({
    'queue-edit': !isReadOnly && queued.length > 0 && (() => {
      setOpen(true);
      requestAnimationFrame(() => list.current?.focus());
    }),
    'queue-send-all-now': !isLocked && steered.length < steerable.length
      && (() => onSteer(steerable.map((item) => item.turnId))),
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
                className={cn('relative ml-auto shrink-0 text-inherit disabled:opacity-(--vis-disabled-item-opacity)', PRESS_THROUGH)}
                onClick={() => {
                  setResuming(true);
                  void client.resumeQueue(sid).catch(report).finally(() => setResuming(false));
                }}
              >
                <ChevronIcon className="size-(--vis-icon-action)" />
              </Button>
            )}
          </div>}
          {/* Limit the tray to four messages and the steer line, and keep it from scrolling sideways. */}
          <CollapsibleContent open={open || inPhaseLine} isKept growsUp hidden={false}>
          <div
            ref={list}
            id={listId}
            role="region"
            aria-label="Queued messages"
            tabIndex={0}
            className="select-none touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain focus-visible:outline-(length:--vis-focus-width) focus-visible:outline-accent-edge focus-visible:outline-offset-[-2px] max-h-[calc(5*var(--layout-footer-height))]"
          >
            <ul role="list" className="m-0 list-none divide-y divide-edge">
              {entries.map((item, place) => {
                if (!item) {
                  return (
                    <li key={STEER_LINE} {...{ [MOTION_KEY]: STEER_LINE }} {...row(place, true)}
                      title="Pull the line: the messages above it go into the running turn at its next step"
                      className={`${dropMarkClass} z-10 flex min-h-[calc(var(--layout-footer-height)-var(--layout-pixel))] cursor-ns-resize touch-none items-center bg-panel edge-inner`}>
                      <SteerLine {...rowKeys(place)} count={steered.length} total={steerable.length} />
                    </li>
                  );
                }
                const index = rows.indexOf(item);
                const isBusy = busyIds.has(item.turnId);
                const actionsDisabled = isBusy || moving || !!item.sending;
                const isSteered = steered.includes(item);
                const ink = isSteered ? 'text-accent-ink' : 'text-white';
                const rich = hasPasteFence(item.preview) || (item.preview.includes('[IMAGE #') && item.attachments.length > 0);
                const editId = `${listId}-edit-${index}`;
                const label = plainMarkdown(item.preview) || item.attachments.map(file => file.filename).join(', ') || '(empty)';
                return (
                  <li
                    key={item.turnId}
                    {...{ [MOTION_KEY]: item.turnId }}
                    {...row(place)}
                    className={`${reorderRowClass} flex min-h-[calc(var(--layout-footer-height)-var(--layout-pixel))] items-center gap-(--layout-gap) edge-inner hover:bg-hover/60 transition-[opacity,background-color] motion-reduce:transition-none${canMove ? ' cursor-grab data-dragging:cursor-grabbing' : ''}${isBusy ? ' opacity-(--vis-disabled-item-opacity)' : ''}`}
                  >
                    <div className="min-w-0 flex-1 face-app type-trace-copy has-[:focus-visible]:outline-(length:--vis-focus-width) has-[:focus-visible]:outline-accent-edge">
                      {isReadOnly ? !rich && <span className={cn('block truncate', ink)}>{label}</span> : <Button
                        {...(canMove && rowKeys(place))}
                        id={editId}
                        aria-label={`Edit queued message ${index + 1}`}
                        title={canMove ? 'Edit queued message. Drag, or use the up and down arrow keys, to reorder' : 'Edit queued message'}
                        variant="plain"
                        className={cn(PRESS_THROUGH, rich ? 'sr-only' : cn('block w-full truncate text-left enabled:hover:underline focus-visible:outline-none', ink))}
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
                      {entries.length === 1 && steerable.includes(item) && (
                        <Button
                          variant="plain"
                          aria-label={`${isSteered ? 'Next step' : 'Steer'}, queued message ${index + 1}`}
                          title={isSteered ? 'Goes into the running turn at its next step. Select to wait for the turn end' : 'Add this message to the running turn at its next step'}
                          className={cn(ROW_ICON_CLASS, 'face-app type-trace-copy', isSteered ? 'text-dialog-hint' : 'text-accent-ink')}
                          disabled={actionsDisabled}
                          onClick={() => onSteer(isSteered ? [] : [item.turnId])}
                        >
                          {isSteered ? 'Next step' : 'Steer'}
                        </Button>
                      )}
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
