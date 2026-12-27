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

/** Why a goal stopped, where neither the user nor the model stopped it. The icon does not say this. */
const STOPS: Partial<Record<GoalTransition['reason'], string>> = {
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
  return (
    <ol className="face-app type-trace-copy">
      {[...goals].reverse().map((goal, index) => (
        <GoalNode key={goal.id} goal={goal} isPresent={index === 0} isLast={index === goals.length - 1} {...details} />
      ))}
    </ol>
  );
}

/** The line with its branch, the state icon above its time, and the words. */
const columns = 'grid grid-cols-[var(--layout-md)_3ch_minmax(0,1fr)] gap-x-(--layout-sm)';
const RAIL = 'left-[calc(var(--layout-md)+var(--layout-xs))]';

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

function GoalNode({ goal, isPresent, isLast, now, jump, excerpt }: Details & {
  goal: SessionGoal; isPresent: boolean; isLast: boolean;
}) {
  const [open, setOpen] = useState(isPresent);
  const body = useId();
  const mark = GOAL_MARKS[goal.status];
  const history = goal.history ?? [];
  const end = history.at(-1);
  // The last change of a replaced goal can name the turn of the next goal, so go to the first one.
  const turn = history.find(({ turn_id }) => turn_id)?.turn_id;
  const objective = goal.objective.trim();
  const answer = end?.actor === 'model' ? end.turn_id : undefined;
  const words = answer && excerpt?.(answer);
  const reason = end && STOPS[end.reason];
  const toggle = () => setOpen((value) => !value);
  const goToGoal = open && turn && jump ? () => jump(turn) : undefined;
  return (
    <li className="relative px-(--layout-md)">
      <Rail isTop={isPresent} isLast={isLast} />
      <div className={columns}>
        <span className="py-(--layout-sm)"><Branch /></span>
        <span className="flex flex-col items-center py-(--layout-sm)">
          <span role="img" aria-label={mark.words} className={`flex h-lh items-center ${mark.ink}`}><StateIcon state={mark.state} /></span>
          {/* `3h 05m` breaks into two lines, so the column stays as narrow as one part. */}
          <TimeLabel inheritTypography className="w-min whitespace-normal text-center text-dialog-hint">{formatDuration(goalTime(goal, now))}</TimeLabel>
        </span>
        <div className="flex min-w-0 items-start gap-(--layout-sm) self-stretch">
          {/* A closed goal opens. The text of an open goal goes to the message that set it. */}
          <Button variant="plain" title={goToGoal ? 'Go to message' : objective} aria-expanded={goToGoal ? undefined : open}
            onClick={goToGoal ?? toggle} className="flex min-w-0 flex-1 items-start self-stretch py-(--layout-sm) text-left text-white hover:underline">
            <span className={`min-w-0 flex-1 ${open ? '[overflow-wrap:anywhere]' : 'truncate'}`}>{objective}</span>
          </Button>
          <span className="flex shrink-0 py-(--layout-sm)">
            <span className="flex h-lh items-center">
              <Button variant="ghost" size="icon" aria-label={open ? 'Hide goal' : 'Show goal'} aria-expanded={open} aria-controls={body}
                data-disclosure-toggle className="text-dialog-hint" onClick={toggle}>
                <ChevronIcon open={open} className={iconSize.mark} />
              </Button>
            </span>
          </span>
        </div>
      </div>
      <CollapsibleContent isInstant id={body} open={open}>
        {(words || reason) && (
          <div className={columns}>
            <div className="col-start-3 min-w-0 pb-(--layout-sm)">
              {answer && words ? (
                <Button variant="plain" disabled={!jump} title="Go to message" onClick={() => jump?.(answer)}
                  className="block w-full text-left text-dialog-hint hover:underline disabled:opacity-100">
                  <TraceProse as="span" className="block type-trace-copy!"><InlineMarkdown>{words}</InlineMarkdown></TraceProse>
                </Button>
              ) : <p className="m-0 text-dialog-hint">{reason}</p>}
            </div>
          </div>
        )}
      </CollapsibleContent>
    </li>
  );
}
