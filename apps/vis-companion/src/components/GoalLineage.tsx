import { useState } from 'react';
import type { GoalTransition, SessionGoal } from '../lib/wire.generated';
import { formatDuration } from '../lib/time-axis';
import { goalTime, GOAL_MARKS } from './goal-marks';
import { StateIcon } from './StateIcon';
import { TraceProse } from './TraceProse';
import { traceGrid, TraceJump, TraceRow } from './TraceRow';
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

/** The active time of a goal. */
export function GoalTime({ goal, now }: { goal: SessionGoal; now: number }) {
  return (
    <Time ms={goalTime(goal, now)} />
  );
}

/** The column fits `999h 59m`, so a ticking time never moves its row. */
function Time({ ms }: { ms?: number }) {
  return (
    <TimeLabel inheritTypography className="inline-block w-[8ch] shrink-0 text-right text-dialog-hint">{ms === undefined ? '' : formatDuration(ms)}</TimeLabel>
  );
}

type Details = Readonly<{
  now: number;
  jump?: (id: string) => void;
  excerpt?: (id: string) => string | undefined;
}>;

/** The goals of a session on one line that points up to the present, with the time that each one took on its left. */
export function GoalLineage({ goals, ...details }: Details & { goals: readonly SessionGoal[] }) {
  return (
    <ol className="face-app type-team">
      {isEnded(goals.at(-1)) && <NoGoalNow />}
      {[...goals].reverse().map((goal, index) => (
        <GoalNode key={goal.id} goal={goal} isPresent={index === 0} isLast={index === goals.length - 1} {...details} />
      ))}
    </ol>
  );
}

/** The time, the icon, the words and the jump control of a change. The fixed widths line up with the row of the goal. */
const changeGrid = 'grid grid-cols-[8ch_var(--vis-icon-row)_minmax(0,1fr)_1.5rem] items-center gap-x-(--layout-gap) py-(--layout-xs)';

/** The center of the state icons: the inset, the chevron, the time, one gap and half an icon. */
const RAIL = 'left-[calc(var(--layout-md)+var(--layout-xl)+8ch+var(--layout-gap)+var(--vis-icon-row)/2)]';

/** The line from a row up to the next one below it. */
function RailLine({ isEnd = false }: { isEnd?: boolean }) {
  return (
    <span aria-hidden="true" data-goal-link
      className={`absolute w-px bg-dialog-hint top-[calc(var(--layout-compact)+1lh)] ${isEnd ? 'bottom-(--layout-lg)' : '-bottom-(--layout-compact)'} ${RAIL}`} />
  );
}

/** The head of the line below an icon. It points up, to what came next. */
function RailArrow() {
  return (
    <svg aria-hidden="true" data-goal-arrow viewBox="0 0 8 6" className="absolute top-full left-1/2 h-1.5 w-2 -translate-x-1/2 fill-current text-dialog-hint">
      <path d="M4 0 8 6H0Z" />
    </svg>
  );
}

const ENDED: readonly string[] = ['complete', 'cleared', 'budget_limited'];
const isEnded = (goal?: SessionGoal) => !!goal && ENDED.includes(goal.status);

/** The present of a session whose last goal ended. */
function NoGoalNow() {
  return (
    <li className={traceGrid}>
      <RailLine />
      <div className="col-span-full flex items-center gap-(--layout-gap) py-(--layout-compact) pl-(--layout-xl)">
        <span className="w-[8ch] shrink-0 text-right text-accent-ink">Now</span>
        <span className="relative text-dialog-hint"><StateIcon state="queued" /><RailArrow /></span>
        <span className="truncate text-dialog-hint">No active goal</span>
      </div>
    </li>
  );
}

function GoalNode({ goal, isPresent, isLast, now, jump, excerpt }: Details & {
  goal: SessionGoal; isPresent: boolean; isLast: boolean;
}) {
  const [open, setOpen] = useState(isPresent);
  const { state, ink, words } = GOAL_MARKS[goal.status];
  const history = goal.history ?? [];
  // The last change of a replaced goal can name the turn of the next goal, so go to the first one.
  const turn = history.find(({ turn_id }) => turn_id)?.turn_id;
  const objective = goal.objective.trim();
  const hasLine = !isLast || (open && history.length > 0);
  return (
    <li className={traceGrid}>
      {hasLine && <RailLine isEnd={isLast} />}
      {isPresent && !isEnded(goal) && <span className="col-start-2 row-start-1 self-center text-accent-ink">Now</span>}
      <TraceRow isWide open={open} toggle={() => setOpen((value) => !value)}
        action={`Go to goal · ${objective.slice(0, 80)}`} onJump={turn && jump ? () => jump(turn) : undefined}
        preview={() => (
          <>
            <div className={changeGrid}>
              <TraceProse className="col-start-3 type-team! text-white">{objective}</TraceProse>
            </div>
            {history.length > 0 && (
              <ol aria-label="Changes of the goal">
                {history.map((entry, index) => (
                  <GoalChange key={`${entry.changed_at}-${entry.reason}`} isFirst={isLast && index === 0} entry={entry} until={history[index + 1]?.changed_at ?? now} jump={jump} excerpt={excerpt} />
                )).reverse()}
              </ol>
            )}
          </>
        )}>
        <span className="flex items-center gap-(--layout-gap)">
          <GoalTime goal={goal} now={now} />
          <span role="img" aria-label={words} className={`relative ${ink}`}><StateIcon state={state} />{hasLine && <RailArrow />}</span>
        </span>
        <span title={objective} className={`truncate group-hover:underline ${open ? ink : 'text-white'}`}>{open ? words : objective}</span>
      </TraceRow>
    </li>
  );
}

/** One change of a goal, in the columns of its row, with the time until the next change. */
function GoalChange({ entry, until, isFirst, jump, excerpt }: Omit<Details, 'now'> & {
  entry: GoalTransition; until: number;
  /** The oldest change of all: nothing leads to it. */
  isFirst: boolean;
}) {
  const { state, ink, words } = GOAL_MARKS[entry.status];
  const turn = entry.turn_id;
  const note = turn && entry.actor === 'model' ? excerpt?.(turn) : undefined;
  return (
    <li title={new Date(entry.changed_at).toLocaleString()}
      className={changeGrid}>
      <Time ms={ENDED.includes(entry.status) ? undefined : Math.max(0, until - entry.changed_at)} />
      <span role="img" aria-label={words} className={`relative bg-panel ${ink}`}><StateIcon state={state} isPast />{!isFirst && <RailArrow />}</span>
      <span className="truncate text-dialog-hint">{reasons[entry.reason]}</span>
      {turn && jump && <TraceJump action={`Go to message · ${reasons[entry.reason]}`} onJump={() => jump(turn)} />}
      {note && <TraceProse className="col-start-3 row-start-2 type-team! text-dialog-hint"><InlineMarkdown>{note}</InlineMarkdown></TraceProse>}
    </li>
  );
}
