import { useLayoutEffect, useRef, useState } from 'react';
import type { GoalTransition, SessionGoal } from '../lib/wire.generated';
import { GOAL_STATUSES } from '../lib/gateway-vocabulary.generated';
import { GOAL_MARKS } from './goal-marks';
import { StateIcon } from './StateIcon';
import { TraceRow, traceGrid } from './TraceRow';
import { Button } from './ui/button';
import { InlineMarkdown } from './ChatContent';
import { TimeLabel } from './ui/time-label';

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
const actors = { user: 'User', model: 'Model', gateway: 'Gateway' };
const stamp = new Intl.DateTimeFormat(undefined, { hour: '2-digit', minute: '2-digit', second: '2-digit', hourCycle: 'h23' });

export function GoalObjective({ text }: { text: string }) {
  const ref = useRef<HTMLDivElement>(null);
  const [expanded, setExpanded] = useState(false);
  const [clipped, setClipped] = useState(false);
  useLayoutEffect(() => {
    const node = ref.current?.querySelector('p');
    if (!node || expanded) return;
    const measure = () => setClipped(node.scrollHeight > node.clientHeight + 1);
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(node);
    return () => observer.disconnect();
  }, [text, expanded]);
  return (
    <div ref={ref} className="shrink-0">
      <p className={`m-0 type-transcript text-white whitespace-pre-wrap [overflow-wrap:anywhere] ${expanded ? '' : 'line-clamp-4 max-h-[4lh]'}`}>
        {text}
      </p>
      {clipped && <Button variant="plain" nativeClick aria-expanded={expanded}
        className="min-h-6 whitespace-nowrap type-trace-caption rhythm-tab text-accent-ink hover:underline"
        onClick={() => setExpanded(!expanded)}>
        {expanded ? 'Show less' : 'Show more'}
      </Button>}
    </div>
  );
}

export function GoalTimeline({ goal, now, jump, excerpt }: {
  goal: SessionGoal; now: number; jump?: (id: string) => void;
  excerpt?: (id: string) => string | undefined;
}) {
  const history = goal.history;
  if (!history?.length) return null;
  const rows = history.map((entry, index) => {
    const next = history[index + 1];
    const ended = ['complete', 'cleared', 'budget_limited'].includes(entry.status);
    const ms = ended ? 0 : Math.max(0, (next?.changed_at ?? now) - entry.changed_at);
    const { ink } = GOAL_MARKS[entry.status];
    // Active and paused have the same amber. In the bar a pause is grey, as a wait is in Team.
    const barInk = entry.status === 'paused' ? 'text-dialog-hint' : ink;
    const date = new Date(entry.changed_at);
    const reason = entry.reason === 'iteration_limit' && goal.iteration_budget
      ? `Limit of ${goal.iteration_budget} iterations reached` : reasons[entry.reason];
    const status = GOAL_STATUSES.find(item => item.status === entry.status)?.title;
    const label = `${date.toLocaleString()} · ${status} · ${actors[entry.actor]} · ${reason}`;
    const id = entry.turn_id;
    const note = id && entry.actor === 'model' ? excerpt?.(id)?.trim() : undefined;
    const key = JSON.stringify([entry.changed_at, entry.turn_id, entry.reason]);
    return { key, entry, ms, ink, barInk, date, label, note, open: id && jump ? () => jump(id) : undefined };
  });
  // One interval fills the whole bar and says nothing.
  const hasBar = rows.filter(({ ms }) => ms > 0).length > 1;
  return (
    <div className="mt-(--layout-sm)">
      {hasBar && <div aria-label="Goal intervals" role="group" className="flex h-5 items-stretch gap-(--layout-hairline)">
        {rows.map(({ key, ms, barInk, label, open }) => (
          <Button key={key} variant="plain" title={label} aria-label={label} tabIndex={-1}
            disabled={!open} onClick={open} style={{ flexGrow: ms, flexBasis: 0 }}
            className={`group flex min-w-px items-center disabled:opacity-100 ${barInk}`}>
            <span className="block h-1.5 w-full bg-current group-hover:h-2" />
          </Button>
        ))}
      </div>}
      {history[0].reason !== 'goal_set' && (
        <p className="type-trace-detail text-dialog-hint">Earlier changes unavailable</p>
      )}
      <ol className="-mx-(--layout-md) face-app type-team">
        {rows.map(({ key, entry, date, ink, label, open, note }, index) => (
          <GoalRow key={key} isPast={index < rows.length - 1} entry={entry} date={date} ink={ink} label={label} onJump={open} note={note} />
        ))}
      </ol>
    </div>
  );
}

function GoalRow({ entry, isPast, date, ink, label, onJump, note }: {
  isPast: boolean;
  entry: GoalTransition;
  date: Date;
  ink: string;
  label: string;
  onJump?: () => void;
  note?: string;
}) {
  const [expanded, setExpanded] = useState(true);
  return (
    <li className={traceGrid} title={label}>
      <TraceRow trailingChevron isPlain open={expanded} toggle={() => setExpanded(value => !value)}
        action={`Go to message · ${label}`} onJump={onJump}
        preview={note ? () => <p className="m-0 type-trace-detail text-dialog-hint [overflow-wrap:anywhere]"><InlineMarkdown>{note}</InlineMarkdown></p> : undefined}>
        <span role="img" aria-label={entry.status} className={`shrink-0 ${ink}`}><StateIcon state={GOAL_MARKS[entry.status].state} isPast={isPast} /></span>
        <span className="min-w-0 flex-1 truncate text-left text-white">{GOAL_STATUSES.find(item => item.status === entry.status)?.title}</span>
        <TimeLabel className="text-dialog-hint">{stamp.format(date)}</TimeLabel>
      </TraceRow>
    </li>
  );
}
