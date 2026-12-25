import type { SessionGoal } from '../lib/wire.generated';

/** The words of a goal status, with the state icon and the ink that Team gives the same state. The tint is that ink as a surface. */
export const GOAL_MARKS: Record<SessionGoal['status'], { state: string; ink: string; tint: string; words: string }> = {
  active: { state: 'running', ink: 'text-accent-ink', tint: 'bg-accent-ink/15', words: 'Goal active' },
  paused: { state: 'paused', ink: 'text-warn', tint: 'bg-warn/15', words: 'Goal paused' },
  blocked: { state: 'blocked', ink: 'text-err-ink', tint: 'bg-err-ink/15', words: 'Goal blocked' },
  budget_limited: { state: 'limited', ink: 'text-warn', tint: 'bg-warn/15', words: 'Goal limit reached' },
  complete: { state: 'done', ink: 'text-ok-ink', tint: 'bg-ok-ink/15', words: 'Goal achieved' },
  cleared: { state: 'cancelled', ink: 'text-warn', tint: 'bg-warn/15', words: 'Goal cleared' },
};
