import type { SessionGoal } from '../lib/wire.generated';

/** The words of a goal status, with the state icon and the ink that Team gives the same state. Only live work has a tint. */
export const GOAL_MARKS: Record<SessionGoal['status'], { state: string; ink: string; tint?: string; words: string }> = {
  active: { state: 'running', ink: 'text-accent-ink', tint: 'bg-live-surface', words: 'Goal active' },
  paused: { state: 'paused', ink: 'text-warn', words: 'Goal paused' },
  blocked: { state: 'blocked', ink: 'text-err-ink', words: 'Goal blocked' },
  budget_limited: { state: 'limited', ink: 'text-warn', words: 'Goal limit reached' },
  complete: { state: 'done', ink: 'text-ok-ink', words: 'Goal achieved' },
  cleared: { state: 'cancelled', ink: 'text-warn', words: 'Goal cleared' },
};

/** Active wall time includes tools; inactive goals keep their persisted time. */
export const goalTime = ({ time_used_ms, status, updated_at }: SessionGoal, now: number) =>
  time_used_ms + (status === 'active' ? Math.max(0, now - updated_at) : 0);

export function goalDuration(goal: SessionGoal, now: number) {
  const seconds = Math.floor(goalTime(goal, now) / 1_000);
  const hours = Math.floor(seconds / 3_600);
  const minutes = Math.floor(seconds / 60) % 60;
  const mm = hours ? String(minutes).padStart(2, '0') : minutes;
  const ss = String(seconds % 60).padStart(hours || minutes ? 2 : 1, '0');
  return `${hours ? `${hours}h ` : ''}${hours || minutes ? `${mm}m ` : ''}${ss}s`;
}
