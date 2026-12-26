import { ArrowUpRight } from 'lucide-react';
import type { GoalTransition, SessionGoal } from '../lib/wire.generated';
import { formatDuration } from '../lib/time-axis';
import { goalTime, GOAL_MARKS } from './goal-marks';
import { StateIcon } from './StateIcon';
import { Button } from './ui/button';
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

/** The active time of a goal. It fits `59m 59s`, so a ticking time never moves its row. */
export function GoalTime({ goal, now }: { goal: SessionGoal; now: number }) {
  return (
    <TimeLabel inheritTypography className="inline-block min-w-[7ch] shrink-0 text-right text-dialog-hint">{formatDuration(goalTime(goal, now))}</TimeLabel>
  );
}

type Details = Readonly<{
  now: number;
  jump?: (id: string) => void;
  excerpt?: (id: string) => string | undefined;
}>;

/** The goals of a session on one line, newest first, with the time that each one took on its left. */
export function GoalLineage({ goals, ...details }: Details & { goals: readonly SessionGoal[] }) {
  return (
    <ol className="face-app type-team">
      {[...goals].reverse().map((goal, index) => (
        <GoalNode key={goal.id} goal={goal} isPresent={index === 0} isLast={index === goals.length - 1} {...details} />
      ))}
    </ol>
  );
}

function GoalNode({ goal, isPresent, isLast, now, jump, excerpt }: Details & {
  goal: SessionGoal; isPresent: boolean; isLast: boolean;
}) {
  const { state, ink, words } = GOAL_MARKS[goal.status];
  // The last change of a replaced goal can name the turn of the next goal, so go to the first one.
  const turn = goal.history?.find(({ turn_id }) => turn_id)?.turn_id;
  const note = isPresent ? goalReason(goal, excerpt) : undefined;
  return (
    <li>
      <Button variant="plain" disabled={!turn || !jump} title={goal.objective.trim()} onClick={() => turn && jump?.(turn)}
        className="group grid w-full min-w-0 grid-cols-[auto_auto_minmax(0,1fr)_auto] gap-x-(--layout-sm) px-(--layout-md) text-left disabled:opacity-100">
        <span className="py-(--layout-compact)"><GoalTime goal={goal} now={now} /></span>
        <span className="flex flex-col items-center gap-(--layout-xs) pt-(--layout-compact)">
          <span role="img" aria-label={words} className={ink}><StateIcon state={state} /></span>
          {!isLast && <span data-goal-link className="w-px flex-1 bg-dialog-hint" />}
        </span>
        <span className="min-w-0 py-(--layout-compact) [overflow-wrap:anywhere]">
          <span className="line-clamp-2 text-white group-enabled:group-hover:underline">{goal.objective.trim()}</span>
          {note && <span className="line-clamp-3 text-dialog-hint"><InlineMarkdown>{note}</InlineMarkdown></span>}
        </span>
        {turn && jump && <ArrowUpRight aria-hidden="true" className="mt-(--layout-compact) size-(--vis-icon-row) text-dialog-hint group-hover:text-accent-ink" />}
      </Button>
    </li>
  );
}

/** The last words of the model. Without them, a goal that stopped says why. */
function goalReason({ history, status }: SessionGoal, excerpt: Details['excerpt']) {
  const end = history?.at(-1);
  const words = end?.turn_id && end.actor === 'model' ? excerpt?.(end.turn_id) : undefined;
  return words ?? (end && ['paused', 'blocked'].includes(status) ? reasons[end.reason] : undefined);
}
