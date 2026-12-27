import { useId, useState } from 'react';
import type { GoalTransition, SessionGoal } from '../lib/wire.generated';
import { formatDuration } from '../lib/time-axis';
import { goalTime, GOAL_MARKS } from './goal-marks';
import { StateIcon } from './StateIcon';
import { TraceProse } from './TraceProse';
import { ChevronIcon } from './icons';
import { Button } from './ui/button';
import { iconSize } from './ui/classes';
import { CollapsibleContent } from './ui/collapsible';
import { TimeLabel } from './ui/time-label';
import { InlineMarkdown } from './Markdown';

/** The goals that the header shows. Its panel has the others. */
const RECENT = 3;

const reasons: Record<GoalTransition['reason'], string> = {
  goal_set: 'Goal set',
  pause_command: 'Pause requested',
  resume_command: 'Resume requested',
  clear_command: 'Goal cleared',
  goal_replaced: 'Next goal set',
  new_message: 'New message resumed work',
  model_blocked: 'Blocker reported',
  model_complete: 'Completion reported',
  iteration_limit: 'Iteration limit reached',
  turn_failed: 'Turn failed',
  turn_cancelled: 'Turn cancelled',
};

/** The last goals as a line of state icons, oldest first. */
export function GoalChain({ goals }: { goals: readonly SessionGoal[] }) {
  return (
    <span data-goal-chain className="flex shrink-0 items-center">
      {goals.slice(-RECENT).map((goal, index) => (
        <span key={goal.id} className={`flex items-center ${GOAL_MARKS[goal.status].ink}`}>
          {index > 0 && <span className="h-px w-2 bg-dialog-hint" />}
          <StateIcon state={GOAL_MARKS[goal.status].state} />
        </span>
      ))}
    </span>
  );
}

type Details = Readonly<{
  now: number;
  jump?: (id: string) => void;
  excerpt?: (id: string) => string | undefined;
}>;

/** The goals of a session, newest first. They branch from one line that points up to the present. */
export function GoalLineage({ goals, ...details }: Details & { goals: readonly SessionGoal[] }) {
  const hasEnded = isEnded(goals.at(-1));
  return (
    <ol className="face-app type-team">
      {hasEnded && <NoGoalNow />}
      {[...goals].reverse().map((goal, index) => (
        <GoalNode key={goal.id} goal={goal} isPresent={index === 0} isTop={index === 0 && !hasEnded} isLast={index === goals.length - 1} {...details} />
      ))}
    </ol>
  );
}

/** The line with its branch, the state icon and the words. */
const columns = 'grid grid-cols-[var(--layout-md)_var(--vis-icon-row)_minmax(0,1fr)] gap-x-(--layout-sm)';
const RAIL = 'left-[calc(var(--layout-md)+var(--layout-xs))]';

const stamp = new Intl.DateTimeFormat(undefined, { day: 'numeric', month: 'short', hour: '2-digit', minute: '2-digit' });

/** The part of the line beside one row. The rows touch, so the parts read as one line. */
function Rail({ isTop, isLast }: { isTop: boolean; isLast: boolean }) {
  return (
    <>
      <span aria-hidden="true" data-goal-link
        className={`absolute w-px bg-dialog-hint ${RAIL} ${isTop ? 'top-(--layout-xs)' : 'top-0'} ${isLast ? 'bottom-[calc(100%-var(--layout-sm)-0.5lh)]' : 'bottom-0'}`} />
      {isTop && (
        <svg aria-hidden="true" data-goal-arrow viewBox="0 0 8 6" className={`absolute top-0 h-1.5 w-2 -translate-x-[3.5px] fill-current text-dialog-hint ${RAIL}`}>
          <path d="M4 0 8 6H0Z" />
        </svg>
      )}
    </>
  );
}

const Branch = () => (
  <span aria-hidden="true" className="flex h-lh items-center pl-(--layout-xs)"><span className="h-px w-full bg-dialog-hint" /></span>
);

const ENDED: readonly string[] = ['complete', 'cleared', 'budget_limited'];
const isEnded = (goal?: SessionGoal) => !!goal && ENDED.includes(goal.status);

/** The present of a session whose last goal ended. */
function NoGoalNow() {
  return (
    <li className="relative px-(--layout-md) pb-(--layout-xs)">
      <Rail isTop isLast={false} />
      <div className={columns}>
        <span className="col-span-2 col-start-2 flex gap-(--layout-sm)">
          <span className="text-accent-ink emphasis-heading">Now</span>
          <span className="text-dialog-hint">No active goal</span>
        </span>
      </div>
    </li>
  );
}

function GoalNode({ goal, isPresent, isTop, isLast, now, jump, excerpt }: Details & {
  goal: SessionGoal; isPresent: boolean; isTop: boolean; isLast: boolean;
}) {
  const [open, setOpen] = useState(isPresent);
  const body = useId();
  const { state, ink, words } = GOAL_MARKS[goal.status];
  const history = goal.history ?? [];
  const end = history.at(-1);
  // The last change of a replaced goal can name the turn of the next goal, so go to the first one.
  const turn = history.find(({ turn_id }) => turn_id)?.turn_id;
  const objective = goal.objective.trim();
  const note = end && modelNote(end, excerpt);
  return (
    <li className="relative px-(--layout-md)">
      <Rail isTop={isTop} isLast={isLast} />
      <Button variant="agent-row" aria-expanded={open} aria-controls={body} data-disclosure-toggle onClick={() => setOpen((value) => !value)}
        className={`${columns} w-full min-w-0 items-start py-(--layout-sm) enabled:hover:bg-transparent!`}>
        <Branch />
        <span aria-hidden="true" className={`flex h-lh items-center ${ink}`}><StateIcon state={state} /></span>
        <span className="min-w-0">
          <span className="flex items-start gap-(--layout-sm)">
            <span title={objective} className={`min-w-0 flex-1 text-white group-hover:underline ${isPresent ? 'emphasis-heading' : ''} ${open ? '[overflow-wrap:anywhere]' : 'truncate'}`}>{objective}</span>
            <span className="flex h-lh shrink-0 items-center"><ChevronIcon open={open} className={`${iconSize.mark} text-dialog-hint group-hover:text-accent-ink`} /></span>
          </span>
          <span className="flex flex-wrap gap-x-(--layout-md) text-dialog-hint">
            {isTop && <span className="text-accent-ink emphasis-heading">Now</span>}
            <span className={ink}>{words}</span>
            <TimeLabel inheritTypography>{formatDuration(goalTime(goal, now))}</TimeLabel>
            {open && !isTop && end && <span className="figures-table">{stamp.format(end.changed_at)}</span>}
          </span>
        </span>
      </Button>
      <CollapsibleContent isInstant id={body} open={open}>
        <div className={columns}>
          <div className="col-start-3 min-w-0 mouse:pb-(--layout-sm)">
            {note && <TraceProse className="pb-(--layout-sm) type-team! text-white"><InlineMarkdown>{note}</InlineMarkdown></TraceProse>}
            {history.length > 0 && (
              <ol aria-label="Changes of the goal">
                {history.map((entry, index) => (
                  <GoalChange key={`${entry.changed_at}-${entry.reason}`} entry={entry} until={history[index + 1]?.changed_at ?? now}
                    jump={jump} excerpt={entry === end ? undefined : excerpt} />
                )).reverse()}
              </ol>
            )}
            {turn && jump && (
              <Button variant="plain" aria-label={`Open message · ${objective.slice(0, 80)}`} onClick={() => jump(turn)}
                className="min-h-(--layout-touch) text-left text-accent-ink hover:underline mouse:min-h-6">Open message</Button>
            )}
          </div>
        </div>
      </CollapsibleContent>
    </li>
  );
}

/** The words of the model at a change that it made. */
const modelNote = ({ turn_id, actor }: GoalTransition, excerpt: Details['excerpt']) =>
  turn_id && actor === 'model' ? excerpt?.(turn_id) : undefined;

/** One change inside a goal, with the time until the next change. The row goes to its message. */
function GoalChange({ entry, until, jump, excerpt }: Omit<Details, 'now'> & { entry: GoalTransition; until: number }) {
  const { state, ink, words } = GOAL_MARKS[entry.status];
  const turn = entry.turn_id;
  const note = modelNote(entry, excerpt);
  return (
    <li title={new Date(entry.changed_at).toLocaleString()}>
      <Button variant="plain" disabled={!turn || !jump} onClick={() => turn && jump?.(turn)}
        className="group flex w-full min-w-0 items-center gap-(--layout-sm) py-(--layout-xs) text-left text-dialog-hint disabled:opacity-100">
        <span role="img" aria-label={words} className={`shrink-0 ${ink}`}><StateIcon state={state} isPast /></span>
        <span className="min-w-0 flex-1 truncate group-enabled:group-hover:underline">{reasons[entry.reason]}</span>
        {!ENDED.includes(entry.status) && <TimeLabel inheritTypography>{formatDuration(Math.max(0, until - entry.changed_at))}</TimeLabel>}
      </Button>
      {note && <TraceProse className="pb-(--layout-xs) type-team! text-dialog-hint"><InlineMarkdown>{note}</InlineMarkdown></TraceProse>}
    </li>
  );
}
