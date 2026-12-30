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

type QueuedTurnsTrayProps = {
  client: GatewayClient;
  sid: string;
  queued: readonly QueuedTurn[];
  paused: QueuePausedMarker | null;
  /** The number of the running turn, or of the last one. The queued turns count on from it. */
  lastTurn?: number;
  /**
   * A turn is running, so the messages wait for its end. Without one the line that gathers
   * the next turn stays hidden.
   */
  running: boolean;
  moving?: boolean;
  /** Move this row, with its new delivery mode when it crossed the gather line. */
  onMove: (item: QueuedTurn, position: number, deliver?: QueuedTurn['deliver']) => void;
  /** Send exactly these rows into the running turn at its next step. */
  onSteer: (ids: readonly string[]) => void;
  /** Send exactly these rows together in the next turn. */
  onGather: (ids: readonly string[]) => void;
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
const ROW_ICON_CLASS = 'relative flex min-h-(--layout-queue-row) shrink-0 items-center focus-visible:outline-(length:--vis-focus-width) focus-visible:outline-accent-edge disabled:opacity-(--vis-disabled-item-opacity) '
  + `after:absolute after:inset-y-0 after:-inset-x-(--layout-sm) after:content-[""] ${PRESS_THROUGH}`;

/** Only plain messages can join another turn; a slash or bang command runs as its own turn. */
function canSteer(item: QueuedTurn): boolean {
  return !isCommandRequest(item.request);
}

/** The key of the gather line among the rows. */
const GATHER_LINE = 'gather-line';

/** The 1-based place of `item` in the shared queue, next to its new neighbour `before` or `after` in the list. */
function queuePlace(queued: readonly QueuedTurn[], item: QueuedTurn, before?: QueuedTurn, after?: QueuedTurn): number {
  const rest = queued.filter((row) => row !== item);
  if (before) return rest.indexOf(before) + 2;
  return after ? rest.indexOf(after) + 1 : queued.indexOf(item) + 1;
}

/** What the queue runs: into the running turn, together in the next turn, then one turn each. */
type Plan = { steered: QueuedTurn[]; group: QueuedTurn[]; rest: QueuedTurn[] };

/** The plan after entry `from` of the list moves to `to`. `null` in the list is the gather line. */
function planMove({ steered, group, rest }: Plan, entries: readonly (QueuedTurn | null)[], from: number, to: number): Plan {
  const next = entries.filter((_, index) => index !== from);
  const item = entries[from];
  next.splice(to, 0, item);
  const line = next.indexOf(null);
  const without = (rows: readonly (QueuedTurn | null)[], gone: readonly QueuedTurn[]) =>
    rows.filter((row): row is QueuedTurn => row !== null && !gone.includes(row));
  if (!item) {
    const all = [...group, ...rest];
    let cut = Math.max(1, line - steered.length);
    // A command cannot join, so a pull down goes on to the next message that can.
    while (to > from && cut < all.length && !canSteer(all[cut - 1])) cut += 1;
    const above = all.slice(0, cut);
    const joined = above.length > 1 && above.some(canSteer) ? above.filter(canSteer) : above.slice(0, 1);
    return { steered, group: joined, rest: without(all, joined) };
  }
  if (line < 0) {
    const [head, ...others] = without(next, steered);
    return { steered: without(next, [...group, ...rest]), group: head ? [head] : [], rest: others };
  }
  const isAbove = next.indexOf(item) < line;
  if (isAbove && steered.includes(item)) return { steered: without(next.slice(0, line), group), group, rest };
  const left = steered.filter((row) => row !== item);
  const above = without(next.slice(0, line), left);
  const below = without(next.slice(line), left);
  const isGroup = group.some((row) => row.deliver === 'next_turn');
  if (isAbove && !isGroup && above[0] === item) {
    // Before a lone first message: this one runs first, alone.
    return { steered: left, group: [item], rest: [...above.slice(1), ...below] };
  }
  if (isAbove && above.length > 1 && !above.every(canSteer)) {
    // A command runs as its own turn, so nothing joins it. The moved row stops under the line.
    const kept = above.filter((row) => row !== item);
    return { steered: left, group: kept, rest: [item, ...below] };
  }
  if (above.length) return { steered: left, group: above, rest: below };
  // The only message of the next turn went under the line, so the one after it runs next.
  const [head, ...others] = below[0] === item && below.length > 1 ? [below[1], item, ...below.slice(2)] : below;
  return { steered: left, group: [head], rest: others };
}

/**
 * The line under the messages of the next turn. User decision: the numbers of the turns explain
 * the queue, so the line has a grip and no words.
 */
function GatherLine({ count, total, isLast, ...keys }: { count: number; total: number; isLast: boolean } & ComponentProps<'div'>) {
  return (
    <div
      {...keys}
      role="slider"
      tabIndex={0}
      aria-label="Messages to send together in the next turn"
      aria-orientation="vertical"
      aria-valuemin={1}
      aria-valuemax={total}
      aria-valuenow={count}
      aria-valuetext={`${count} of ${total} in the next turn`}
      // The reach covers the edges of both rows. Under the last row it stays inside the list.
      className={cn('group absolute inset-x-0 flex h-4 justify-center focus-visible:outline-none', isLast ? 'bottom-0 items-end' : '-top-2 items-center')}
    >
      <span aria-hidden="true" className={cn('absolute inset-x-0 border-t border-accent-ink', isLast ? 'bottom-0' : 'top-1/2')} />
      <span aria-hidden="true" data-grip className={cn('relative w-7 border border-accent-ink bg-panel group-hover:bg-accent-ink group-focus-visible:bg-accent-ink group-focus-visible:outline-(length:--vis-focus-width) group-focus-visible:outline-accent-edge', isLast ? 'h-1.5' : 'h-2')} />
    </div>
  );
}

/** The queue in the running line. User decision: its icon only. The label has the name and the count. It opens the list under the line. */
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
      className="relative z-10 vertical-target w-auto min-h-0 mouse:min-h-0 shrink-0 text-accent-ink rhythm-trace after:-inset-x-(--layout-sm)">
      <ListPlus aria-hidden="true" className="size-(--vis-icon-row)" />
    </CollapsibleTrigger>
  );
}

/**
 * Gateway-owned queued turns, including in-place edit, remove, order, the gather line and
 * paused-queue recovery.
 */
export function QueuedTurnsTray({
  client,
  sid,
  queued,
  paused,
  lastTurn,
  running,
  moving = false,
  onMove,
  onSteer,
  onGather,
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
  const steered = running ? queued.filter((item) => item.deliver === 'next_iteration') : [];
  const gathered = queued.filter((item) => !!item.deliver && item.deliver !== 'turn_end' && !steered.includes(item));
  const waiting = queued.filter((item) => !steered.includes(item) && !gathered.includes(item));
  // Without a group the first message is the next turn, alone.
  const plan: Plan = gathered.length ? { steered, group: gathered, rest: waiting }
    : { steered, group: waiting.slice(0, 1), rest: waiting.slice(1) };
  const rows = [...plan.steered, ...plan.group, ...plan.rest];
  // User decision: one message has nothing to divide, so it has the word Steer and no line.
  const hasLine = isSteering && plan.group.length + plan.rest.length > 1;
  const entries: (QueuedTurn | null)[] = hasLine ? [...plan.steered, ...plan.group, null, ...plan.rest] : rows;
  const canMove = !isReadOnly && entries.length > 1 && (hasLine || !steered.length);
  const list = useRef<HTMLDivElement>(null);
  const reorder = (from: number, to: number) => {
    const next = planMove(plan, entries, from, to);
    const item = entries[from];
    const idsOf = (group: readonly QueuedTurn[]) => [...next.steered, ...group].map((row) => row.turnId);
    if (!item) {
      if (next.group.length === plan.group.length && next.group.every((row) => plan.group.includes(row))) return;
      // The first message of the queue runs next without a mark.
      onGather(idsOf(next.group.length > 1 || next.group[0] !== queued.find((row) => !steered.includes(row)) ? next.group : []));
      return;
    }
    const isJoined = next.group.includes(item);
    if (isJoined && !gathered.length && next.group.length > 1) {
      onGather(idsOf(next.group));
      return;
    }
    const isSteered = next.steered.includes(item);
    const deliver = isSteered ? 'next_iteration' : isJoined && gathered.length ? 'next_turn' : 'turn_end';
    const side = isSteered ? next.steered : deliver === 'next_turn' ? next.group
      : gathered.some((row) => row !== item) ? next.rest : [...next.group, ...next.rest];
    const at = side.indexOf(item);
    const place = queuePlace(queued, item, side[at - 1], side[at + 1]);
    if (hasLine && deliver !== (item.deliver ?? 'turn_end')) onMove(item, place, deliver);
    else if (place !== queued.indexOf(item) + 1) onMove(item, place);
  };
  const isLocked = moving || busyIds.size > 0 || queued.some((item) => !!item.sending);
  const [drag, setDrag] = useState<{ from: number; to: number } | null>(null);
  const { row, rowKeys } = useListReorder(list, entries.map((item) => item?.turnId ?? GATHER_LINE), reorder,
    !canMove || !open || isLocked, setDrag);
  // A drag shows the turns that a drop here makes.
  const shown = drag && drag.from < entries.length ? planMove(plan, entries, drag.from, drag.to) : plan;
  /** How many turns after the last one this message runs. */
  const turnsAhead = (item: QueuedTurn) => shown.steered.includes(item) ? 0
    : shown.group.includes(item) ? 1 : shown.rest.indexOf(item) + 2;
  const labelWidth = `T${(lastTurn ?? 0) + shown.rest.length + 1}`.length;
  useCommands({
    'queue-edit': !isReadOnly && queued.length > 0 && (() => {
      setOpen(true);
      requestAnimationFrame(() => list.current?.focus());
    }),
    'queue-send-all-now': !isLocked && steerable.some((item) => !steered.includes(item))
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
              aria-label="Queued" title="Queued messages" aria-controls={listId} data-step-digest className="w-auto min-h-0 rhythm-trace after:absolute after:inset-0">
              <ListPlus aria-hidden="true" className="size-(--vis-icon-row) text-white" />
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
          {/* Leave room for the draft in landscape. Only the list scrolls. */}
          <CollapsibleContent open={open || inPhaseLine} isKept growsUp hidden={false}>
          <div
            ref={list}
            id={listId}
            role="region"
            aria-label="Queued messages"
            tabIndex={0}
            className="select-none touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain focus-visible:outline-(length:--vis-focus-width) focus-visible:outline-accent-edge focus-visible:outline-offset-[-2px] max-h-[min(30dvh,calc(5*var(--layout-queue-row)))]"
          >
            <ul role="list" className="m-0 list-none">
              {entries.map((item, place) => {
                if (!item) {
                  return (
                    <li key={GATHER_LINE} {...{ [MOTION_KEY]: GATHER_LINE }} {...row(place, { min: steered.length + 1 })}
                      title="Pull to choose the messages that go together in the next turn"
                      className={`${dropMarkClass} z-10 h-0 cursor-ns-resize touch-none`}>
                      <GatherLine {...rowKeys(place)} isLast={place === entries.length - 1} count={shown.group.length}
                        total={Math.max(1, steerable.filter((row) => !steered.includes(row)).length)} />
                    </li>
                  );
                }
                const index = rows.indexOf(item);
                const isBusy = busyIds.has(item.turnId);
                const actionsDisabled = isBusy || moving || !!item.sending;
                const isSteered = steered.includes(item);
                const ahead = turnsAhead(item);
                const above = entries[place - 1];
                // One number names the whole group. The other rows keep it for a screen reader.
                const isRepeat = index > 0 && turnsAhead(rows[index - 1]) === ahead;
                const isAlone = isSteering && !hasLine && !isSteered && steerable.includes(item);
                const rich = hasPasteFence(item.preview) || (item.preview.includes('[IMAGE #') && item.attachments.length > 0);
                const editId = `${listId}-edit-${index}`;
                const label = plainMarkdown(item.preview) || item.attachments.map(file => file.filename).join(', ') || '(empty)';
                return (
                  <li
                    key={item.turnId}
                    {...{ [MOTION_KEY]: item.turnId }}
                    {...row(place)}
                    className={`${reorderRowClass} flex min-h-(--layout-queue-row) items-center gap-(--layout-gap) edge-inner hover:bg-hover/60 transition-[opacity,background-color] motion-reduce:transition-none${canMove ? ' cursor-grab data-dragging:cursor-grabbing' : ''}${ahead === 1 && entries.length > 1 ? ' bg-input' : ''}${above && !isRepeat ? ' border-t border-edge' : ''}${isBusy ? ' opacity-(--vis-disabled-item-opacity)' : ''}`}
                  >
                    {lastTurn !== undefined && (
                      <span data-turn-label className={cn('shrink-0 whitespace-pre face-app type-trace-copy', ahead < 2 ? 'text-accent-ink' : 'text-dialog-hint', isRepeat && 'opacity-0')}>
                        {`T${lastTurn + ahead}`.padEnd(labelWidth)}
                      </span>
                    )}
                    <div className="min-w-0 flex-1 face-app type-trace-copy has-[:focus-visible]:outline-(length:--vis-focus-width) has-[:focus-visible]:outline-accent-edge">
                      {isReadOnly ? !rich && <span className="block truncate text-white">{label}</span> : <Button
                        {...(canMove && rowKeys(place))}
                        id={editId}
                        aria-label={`Edit queued message ${index + 1}`}
                        title={canMove ? 'Edit queued message. Drag, or use the up and down arrow keys, to reorder' : 'Edit queued message'}
                        variant="plain"
                        className={cn(PRESS_THROUGH, rich ? 'sr-only' : 'block min-h-(--layout-queue-row) w-full truncate text-left text-white enabled:hover:underline focus-visible:outline-none')}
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
                        <label htmlFor={isReadOnly ? undefined : editId} className="block min-h-(--layout-queue-row) cursor-pointer content-center text-white [&_*]:select-none">
                          {/* A chip that does not fit wraps out of the one visible line. It is never cut in half. */}
                          <span className="line-clamp-1 break-all"><QueuedPreview item={item} client={client} sid={sid} /></span>
                        </label>
                      )}
                    </div>
                    {/* Each action owns one row. The glyph follows the running line. */}
                    {!isReadOnly && <div data-reorder-ignore className="relative z-20 flex shrink-0 items-center gap-(--layout-gap)">
                      {(isSteered || isAlone) && (<>
                        <Button
                          type="button"
                          size="inline"
                          aria-pressed={isSteered}
                          aria-label={`Steer, queued message ${index + 1}`}
                          title={isSteered ? 'Goes into the running turn at its next step. Select to wait for the turn end' : 'Add this message to the running turn at its next step'}
                          className={cn('queue-action shrink-0', isSteered && 'border-white bg-transparent text-white emphasis-brand enabled:hover:bg-white/5', PRESS_THROUGH)}
                          disabled={actionsDisabled}
                          onClick={() => onSteer(isSteered
                            ? steered.filter((row) => row !== item).map((row) => row.turnId)
                            : [...steered, item].map((row) => row.turnId))}
                        >
                          Steer
                        </Button>
                        <span aria-hidden="true" data-action-divider className="h-3.5 border-l border-code-duration/40" />
                      </>)}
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
