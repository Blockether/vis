import { useState, type MouseEvent } from 'react';
import { ArrowUpRight } from 'lucide-react';
import type { GoalTransition, SessionGoal } from '../lib/wire.generated';
import { goalDuration, GOAL_MARKS } from './goal-marks';
import { StateIcon } from './StateIcon';
import { Button } from './ui/button';
import { InlineMarkdown } from './Markdown';

/** The goals that the header and a panel opened from it show. An ellipsis stands for the older ones. */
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

/** Opens the whole line. Absent while the header shows every goal. */
export function OlderGoals({ goals, isOpen, onClick }: {
  goals: readonly SessionGoal[]; isOpen: boolean; onClick: (event: MouseEvent<HTMLButtonElement>) => void;
}) {
  if (goals.length <= RECENT) return null;
  const label = `Show all ${goals.length} goals`;
  return (
    <Button variant="plain" title={label} aria-label={label} aria-haspopup="dialog" aria-expanded={isOpen}
      className="flex min-h-6 min-w-6 shrink-0 items-center justify-center type-control-detail text-dialog-hint hover:text-accent-ink" onClick={onClick}>
      …<span className="ml-(--layout-xs) h-px w-2 bg-dialog-hint" />
    </Button>
  );
}

type Details = Readonly<{
  now: number;
  jump?: (id: string) => void;
  excerpt?: (id: string) => string | undefined;
}>;

/** The goals of a session on one line, newest first. The present goal starts open. */
export function GoalLineage({ goals, isWhole, ...details }: Details & { goals: readonly SessionGoal[]; isWhole: boolean }) {
  const [showsAll, setShowsAll] = useState(isWhole);
  const older = showsAll ? 0 : Math.max(0, goals.length - RECENT);
  const rows = goals.slice(older).reverse();
  return (
    <ol className="face-app type-control-detail">
      {rows.map((goal, index) => (
        <GoalNode key={goal.id} goal={goal} isPresent={index === 0} isLast={!older && index === rows.length - 1} {...details} />
      ))}
      {older > 0 && (
        <li>
          <Button variant="plain" className="flex items-center gap-(--layout-md) py-(--layout-compact) text-dialog-hint hover:text-accent-ink"
            onClick={() => setShowsAll(true)}>
            <span aria-hidden="true" className="w-(--vis-icon-row) text-center">…</span>
            {older} earlier goal{older === 1 ? '' : 's'}
          </Button>
        </li>
      )}
    </ol>
  );
}

function GoalNode({ goal, isPresent, isLast, now, jump, excerpt }: Details & {
  goal: SessionGoal; isPresent: boolean; isLast: boolean;
}) {
  const [expanded, setExpanded] = useState(isPresent);
  const { state, ink, words } = GOAL_MARKS[goal.status];
  const end = goal.history?.at(-1);
  const turn = end?.turn_id;
  return (
    <li className="grid grid-cols-[auto_minmax(0,1fr)_auto] gap-x-(--layout-md)">
      <span className="flex flex-col items-center gap-(--layout-xs) pt-(--layout-compact)">
        <span role="img" aria-label={words} className={ink}><StateIcon state={state} /></span>
        {!isLast && <span data-goal-link className="-mb-(--layout-hairline) w-px flex-1 bg-dialog-hint" />}
      </span>
      <div className="min-w-0 pb-(--layout-xs)">
        <Button variant="plain" aria-expanded={expanded} onClick={() => setExpanded((value) => !value)}
          className="block w-full min-w-0 py-(--layout-compact) text-left text-white hover:text-accent-ink">
          <span className={expanded ? 'block emphasis-heading [overflow-wrap:anywhere]' : 'block truncate'}>{goal.objective.trim()}</span>
        </Button>
        {expanded && <GoalFacts goal={goal} end={end} now={now} note={turn && end.actor === 'model' ? excerpt?.(turn) : undefined} />}
      </div>
      {turn && jump ? (
        <Button variant="ghost" size="icon" className="mt-(--layout-xs) self-start text-dialog-hint" title="Go to message"
          aria-label={`Go to message · ${goal.objective.slice(0, 80)}`} onClick={() => jump(turn)}>
          <ArrowUpRight className="size-(--vis-icon-row)" />
        </Button>
      ) : <span />}
    </li>
  );
}

function GoalFacts({ goal, end, now, note }: { goal: SessionGoal; end?: GoalTransition; now: number; note?: string }) {
  const { ink, words } = GOAL_MARKS[goal.status];
  const { iterations_used: used, iteration_budget: budget } = goal;
  const iterations = budget === null ? `${used} iteration${used === 1 ? '' : 's'}` : `${used}/${budget} iterations`;
  // Without words of the model, a goal that stopped says why.
  const stopped = end && ['paused', 'blocked'].includes(goal.status) ? reasons[end.reason] : undefined;
  return (
    <div className="pb-(--layout-sm) text-dialog-hint" title={end && new Date(end.changed_at).toLocaleString()}>
      <p className="figures-table"><span className={ink}>{words}</span>, {iterations}, {goalDuration(goal, now)}</p>
      {(note ?? stopped) && <p className="pt-(--layout-xs) [overflow-wrap:anywhere]"><InlineMarkdown>{note ?? stopped ?? ''}</InlineMarkdown></p>}
    </div>
  );
}
