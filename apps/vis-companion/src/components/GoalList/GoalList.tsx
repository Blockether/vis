import type { SessionGoal } from '@/lib/wire.generated';
import { formatDuration } from '@/lib/time-axis';
import { goalTime, GOAL_MARKS } from './goal-marks';
import { StateIcon } from '@/components/StateIcon/StateIcon';
import { Button } from '@/components/Button/Button';
import { TimeLabel } from '@/components/TimeLabel/TimeLabel';

/** The goals of a session, newest first. A goal goes to the message that set it. */
export function GoalList({ goals, now, jump }: {
  goals: readonly SessionGoal[]; now: number; jump?: (id: string) => void;
}) {
  return (
    <ol className="face-app type-trace-copy">
      {[...goals].reverse().map((goal) => {
        const { state, ink, words } = GOAL_MARKS[goal.status];
        // The last change of a replaced goal can name the turn of the next goal, so go to the first one.
        const turn = goal.history.find(({ turn_id }) => turn_id)?.turn_id;
        const objective = goal.objective.trim();
        return (
          <li key={goal.id}>
            <Button variant="plain" title={objective} disabled={!turn || !jump} onClick={() => turn && jump?.(turn)}
              className="group flex min-h-(--layout-touch) w-full min-w-0 items-center gap-(--layout-sm) px-(--layout-md) py-(--layout-compact) text-left disabled:opacity-100 mouse:min-h-0">
              <span role="img" aria-label={words} className={`shrink-0 ${ink}`}><StateIcon state={state} /></span>
              <span className="min-w-0 flex-1 truncate text-white group-enabled:group-hover:underline">{objective}</span>
              <TimeLabel inheritTypography className="shrink-0 text-dialog-hint">{formatDuration(goalTime(goal, now))}</TimeLabel>
            </Button>
          </li>
        );
      })}
    </ol>
  );
}
