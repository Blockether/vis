import type { SessionGoal } from '../lib/wire.generated';

/** The words of a goal status, with the state icon and the ink that Team gives the same state. */
export const GOAL_MARKS: Record<SessionGoal['status'], { state: string; ink: string; words: string }> = {
  active: { state: 'running', ink: 'text-accent-ink', words: 'Goal active' },
  paused: { state: 'paused', ink: 'text-warn', words: 'Goal paused' },
  blocked: { state: 'blocked', ink: 'text-err-ink', words: 'Goal blocked' },
  budget_limited: { state: 'limited', ink: 'text-warn', words: 'Goal limit reached' },
  complete: { state: 'done', ink: 'text-ok-ink', words: 'Goal achieved' },
  cleared: { state: 'cancelled', ink: 'text-warn', words: 'Goal cleared' },
};
