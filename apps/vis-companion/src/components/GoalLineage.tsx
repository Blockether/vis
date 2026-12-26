import { useId, useState } from 'react';
import type { GoalTransition, SessionGoal } from '../lib/wire.generated';
import { formatDuration } from '../lib/time-axis';
import { goalTime, GOAL_MARKS } from './goal-marks';
import { StateIcon } from './StateIcon';
import { TraceProse } from './TraceProse';
import { TraceJump } from './TraceRow';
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

/** The column fits `999h 59m`, so a ticking time never moves its row. */
function Time({ ms }: { ms?: number }) {
  return <TimeLabel inheritTypography className="text-right text-dialog-hint">{ms === undefined ? '' : formatDuration(ms)}</TimeLabel>;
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

/** The time, the icon, the words and the jump control. All rows of the panel share these columns. */
const columns = 'grid grid-cols-[8ch_var(--vis-icon-row)_minmax(0,1fr)_1.5rem] gap-x-(--layout-md)';

/** The center of the state icons: the inset, the time, one gap and half an icon. */
const RAIL = 'left-[calc(var(--layout-md)+8ch+var(--layout-md)+var(--vis-icon-row)/2)]';

const stamp = new Intl.DateTimeFormat(undefined, { day: 'numeric', month: 'short', hour: '2-digit', minute: '2-digit' });

/** The line from a row up to the next one below it. */
function RailLine({ isEnd = false }: { isEnd?: boolean }) {
  return (
    <span aria-hidden="true" data-goal-link
      className={`absolute w-px bg-dialog-hint top-[calc(var(--layout-sm)+1lh)] ${isEnd ? 'bottom-(--layout-xl)' : '-bottom-(--layout-sm)'} ${RAIL}`} />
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
    <li className={`relative ${columns} px-(--layout-md) py-(--layout-sm)`}>
      <RailLine />
      <span className="text-right text-accent-ink">Now</span>
      <span className="relative h-lh self-start text-dialog-hint"><StateIcon state="queued" /><RailArrow /></span>
      <span className="truncate text-dialog-hint">No active goal</span>
    </li>
  );
}

function GoalNode({ goal, isPresent, isLast, now, jump, excerpt }: Details & {
  goal: SessionGoal; isPresent: boolean; isLast: boolean;
}) {
  const [open, setOpen] = useState(isPresent);
  const body = useId();
  const { state, ink, words } = GOAL_MARKS[goal.status];
  const history = goal.history ?? [];
  const end = history.at(-1);
  const isNow = isPresent && !isEnded(goal);
  // The last change of a replaced goal can name the turn of the next goal, so go to the first one.
  const turn = history.find(({ turn_id }) => turn_id)?.turn_id;
  const objective = goal.objective.trim();
  const hasLine = !isLast || (open && history.length > 0);
  const note = end && modelNote(end, excerpt);
  return (
    <li className={`relative ${columns} px-(--layout-md)`}>
      {hasLine && <RailLine isEnd={isLast} />}
      <Button variant="agent-row" aria-expanded={open} aria-controls={body} data-disclosure-toggle onClick={() => setOpen((value) => !value)}
        className="relative col-span-3 grid min-w-0 grid-cols-subgrid items-start py-(--layout-sm) enabled:hover:bg-transparent!">
        <Time ms={goalTime(goal, now)} />
        <span role="img" aria-label={words} className={`relative flex h-lh items-center ${ink}`}><StateIcon state={state} />{hasLine && <RailArrow />}</span>
        <span className="min-w-0">
          <span className="flex items-start gap-(--layout-sm)">
            <span title={objective} className={`min-w-0 flex-1 text-white group-hover:underline ${isPresent ? 'emphasis-heading' : ''} ${open ? '[overflow-wrap:anywhere]' : 'truncate'}`}>{objective}</span>
            <span className="flex h-lh shrink-0 items-center"><ChevronIcon open={open} className={`${iconSize.mark} text-dialog-hint group-hover:text-accent-ink`} /></span>
          </span>
          {(open || isNow) && (
            <span className="flex flex-wrap gap-x-(--layout-sm) pt-(--layout-xs) text-dialog-hint">
              {isNow && <span className="text-accent-ink emphasis-heading">Now</span>}
              <span className={ink}>{words}</span>
              {!isNow && end && <span className="figures-table">{stamp.format(end.changed_at)}</span>}
            </span>
          )}
        </span>
      </Button>
      {turn && jump && <TraceJump isPlain action={`Go to goal · ${objective.slice(0, 80)}`} onJump={() => jump(turn)} className="col-start-4 row-start-1 mt-(--layout-sm) h-lh self-start!" />}
      <div className="col-span-full min-w-0">
        <CollapsibleContent isInstant id={body} open={open} className="pb-(--layout-md)">
          {note && <div className={columns}><TraceProse className="col-start-3 pb-(--layout-sm) type-team! text-white"><InlineMarkdown>{note}</InlineMarkdown></TraceProse></div>}
          {history.length > 0 && (
            <ol aria-label="Changes of the goal">
              {history.map((entry, index) => (
                <GoalChange key={`${entry.changed_at}-${entry.reason}`} isFirst={isLast && index === 0} entry={entry} until={history[index + 1]?.changed_at ?? now}
                  jump={jump} excerpt={entry === end ? undefined : excerpt} />
              )).reverse()}
            </ol>
          )}
        </CollapsibleContent>
      </div>
    </li>
  );
}

/** The words of the model at a change that it made. */
const modelNote = ({ turn_id, actor }: GoalTransition, excerpt: Details['excerpt']) =>
  turn_id && actor === 'model' ? excerpt?.(turn_id) : undefined;

/** One change of a goal, in the columns of its row, with the time until the next change. */
function GoalChange({ entry, until, isFirst, jump, excerpt }: Omit<Details, 'now'> & {
  entry: GoalTransition; until: number;
  /** The oldest change of all: nothing leads to it. */
  isFirst: boolean;
}) {
  const { state, ink, words } = GOAL_MARKS[entry.status];
  const turn = entry.turn_id;
  const note = modelNote(entry, excerpt);
  return (
    <li title={new Date(entry.changed_at).toLocaleString()} className={`${columns} items-center py-(--layout-xs)`}>
      <Time ms={ENDED.includes(entry.status) ? undefined : Math.max(0, until - entry.changed_at)} />
      <span role="img" aria-label={words} className={`relative bg-panel ${ink}`}><StateIcon state={state} isPast />{!isFirst && <RailArrow />}</span>
      <span className="truncate text-dialog-hint">{reasons[entry.reason]}</span>
      {turn && jump && <TraceJump isPlain action={`Go to message · ${reasons[entry.reason]}`} onJump={() => jump(turn)} />}
      {note && <TraceProse className="col-start-3 row-start-2 type-team! text-dialog-hint"><InlineMarkdown>{note}</InlineMarkdown></TraceProse>}
    </li>
  );
}
