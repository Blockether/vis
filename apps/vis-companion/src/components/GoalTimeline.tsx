import { useLayoutEffect, useRef, useState } from 'react';
import { ArrowUpRight, Check, CircleAlert, CircleX, Pause, Play, TimerOff } from 'lucide-react';
import type { GoalTransition, SessionGoal } from '../lib/types';
import { GOAL_STATUSES } from '../lib/gateway-vocabulary.generated';
import { formatDuration } from '../lib/time-axis';
import { Button } from './ui/button';
import { JustifiedProse } from './JustifiedProse';
import { PROSE } from './ui/text';
import { TimeLabel } from './ui/time-label';

const reasons: Record<GoalTransition['reason'], string> = {
  goal_set: 'Goal set',
  pause_command: 'Pause requested',
  resume_command: 'Resume requested',
  cancel_command: 'Cancellation requested',
  clear_command: 'Goal cleared',
  new_message: 'New message resumed work',
  model_blocked: 'Blocker reported',
  model_complete: 'Completion reported',
  iteration_limit: 'Iteration limit reached',
  turn_failed: 'Turn failed',
  turn_cancelled: 'Turn cancelled',
};
const actors = { user: 'User', model: 'Model', gateway: 'Gateway' };
const icons = {
  active: Play, paused: Pause, blocked: CircleAlert, budget_limited: TimerOff,
  complete: Check, cancelled: CircleX, cleared: CircleX,
};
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
      <JustifiedProse className={`${PROSE} whitespace-pre-wrap [overflow-wrap:anywhere] ${expanded ? '' : 'line-clamp-4 max-h-[4lh]'}`}>
        {text}
      </JustifiedProse>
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
    const ended = ['complete', 'cancelled', 'cleared', 'budget_limited'].includes(entry.status);
    const ms = ended ? 0 : Math.max(0, (next?.changed_at ?? now) - entry.changed_at);
    const ink = entry.status === 'active' || entry.status === 'complete' ? 'text-ok'
      : entry.status === 'paused' || entry.status === 'budget_limited' ? 'text-warn' : 'text-err-ink';
    const date = new Date(entry.changed_at);
    const reason = entry.reason === 'iteration_limit' && goal.iteration_budget
      ? `Limit of ${goal.iteration_budget} iterations reached` : reasons[entry.reason];
    const status = GOAL_STATUSES.find(item => item.status === entry.status)?.title;
    const label = `${date.toLocaleString()} · ${status} · ${actors[entry.actor]} · ${reason}`;
    const id = entry.turn_id;
    const note = id && (entry.reason === 'model_blocked' || entry.reason === 'turn_failed')
      ? excerpt?.(id) : undefined;
    return { entry, ms, ink, date, label, reason, next, ended, note, open: id && jump ? () => jump(id) : undefined };
  });
  return (
    <div className="mt-(--layout-sm)">
      <div aria-label="Goal intervals" role="group" className="flex h-5 items-stretch">
        {rows.map(({ ms, ink, label, open }, i) => (
          <Button key={i} variant="plain" title={label} aria-label={label} tabIndex={-1}
            disabled={!open} onClick={open} style={{ flexGrow: ms, flexBasis: 0 }}
            className={`group flex min-w-px items-center disabled:opacity-100 ${ink}`}>
            <span className="block h-1.5 w-full bg-current group-hover:h-2" />
          </Button>
        ))}
      </div>
      {history[0].reason !== 'goal_set' && (
        <p className="type-trace-detail text-dialog-hint">Earlier changes unavailable</p>
      )}
      <ol className="mt-(--layout-xs)">
        {rows.map(({ entry, next, ended, ms, date, ink, reason, label, open, note }, i) => {
          const Icon = icons[entry.status];
          return (
            <li key={i} className="py-(--layout-xs)" title={label}>
              <div className="flex items-center gap-(--layout-sm)">
                <Icon className={`size-3.5 shrink-0 ${ink}`} aria-label={entry.status} />
                <TimeLabel className="text-dialog-hint">{stamp.format(date)}</TimeLabel>
                {open && <Button variant="plain" size="icon" aria-label={`Go to message · ${label}`}
                  className="text-dialog-hint hover:text-accent-ink" onClick={open}>
                  <ArrowUpRight aria-hidden className="size-3.5" />
                </Button>}
                <TimeLabel className="ml-auto text-dialog-hint">{next ? (ms < 1000 ? '<1s' : formatDuration(ms)) : ended ? '' : 'Now'}</TimeLabel>
              </div>
              <JustifiedProse className={`mt-0.5 ${PROSE} [overflow-wrap:anywhere]`}>{note || reason}</JustifiedProse>
            </li>
          );
        })}
      </ol>
    </div>
  );
}
