import { createContext, type ReactNode } from 'react';
import { preferRunningRow } from '../lib/activity';
import { shellCaption, shellLabels, type ShellIcon } from '../lib/shell-caption';
import type { ActivityProjection, ActivityRow } from '../lib/wire.generated';

/** One counter in the margin: the words, and the tone that repeats them. */
export interface ActivityCostPart {
  readonly text: string;
  readonly icon?: 'failure' | 'cancelled' | 'mutation' | 'observation' | 'verification' | 'external' | ShellIcon;
  readonly running?: number;
  /** Empty for the margin's own ink — a count that needs no colour to be read. */
  readonly tone: string;
}

export const activityIconLimit = 3;

// Count a shell job once across receipts, even if a later read or wait shares
// its handle. Without a handle two identical commands can be distinct runs.
export function activityCostParts(activity?: ActivityProjection, limit = activityIconLimit): readonly ActivityCostPart[] {
  const handles = new Map<string, ShellIcon>();
  const commands = new Map<ShellIcon, number>();
  let current: ActivityRow | undefined;
  let leading: ActivityCostPart['icon'];
  const counts = { mutation: 0, observation: 0, verification: 0, external: 0 };
  for (const row of activity?.rows ?? []) {
    const signal = row.signal;
    current = preferRunningRow(current, row);
    if (signal === 'external' && row.presenter === 'shell') {
      const handle = row.handle_id ?? row.presentation?.handle_id;
      const previous = handle ? handles.get(handle) : undefined;
      const icon = previous ?? shellCaption(row).icon;
      if (current === row) leading = icon;
      if (previous) continue;
      if (handle) handles.set(handle, icon);
      commands.set(icon, (commands.get(icon) ?? 0) + 1);
    } else if (signal === 'mutation' || signal === 'observation' ||
               signal === 'verification' || signal === 'external') {
      if (current === row) leading = signal;
      counts[signal]++;
    }
  }
  const parts: (ActivityCostPart & { count: number })[] = [];
  function add(kind: keyof typeof counts, tone: string) {
    const count = counts[kind];
    if (!count) return;
    const plural = count === 1 || kind === 'external' ? '' : 's';
    parts.push({ count, icon: kind, text: `${count} ${kind}${plural}`, tone });
  }
  function addCommand(icon: ShellIcon, count: number) {
    const tool = commands.size > 1 ? shellLabels[icon] + ' ' : '';
    const text = `${count} ${tool}command${count === 1 ? '' : 's'}`;
    parts.push({ count, icon, text, tone: 'text-code-syntax-special' });
  }
  add('mutation', 'text-accent-ink');
  add('observation', 'text-code-syntax-keyword');
  add('verification', '');
  for (const [icon, count] of commands) addCommand(icon, count);
  add('external', 'text-code-syntax-special');
  // Keep the activity behind the title visible. Rank by frequency only for long lists.
  const crowded = parts.length > limit;
  if (crowded || commands.size > 1) {
    parts.sort((a, b) => Number(b.icon === leading) - Number(a.icon === leading) ||
      (crowded ? b.count - a.count : 0));
  }
  return parts;
}

/** Expanding either heading reveals all tools. Always keep failures and stops in view. */
export function activitySummary(activity: ActivityProjection, states: readonly ActivityCostPart[], open: boolean) {
  const limit = Math.max(1, activityIconLimit - states.length);
  const costs = activityCostParts(activity, limit);
  if (open || costs.length <= limit) return { parts: [...costs, ...states], hidden: [] };
  return { parts: [...costs.slice(0, limit), ...states], hidden: costs.slice(limit) };
}

export function activityStatePart(
  count: number,
  state: 'running' | 'failed' | 'cancelled' | 'interrupted' | 'not run',
  tone = '',
): ActivityCostPart {
  const text = `${count} ${state}`;
  if (state === 'running') return { running: count, text, tone };
  // Nothing happened, so it has no mark of an outcome.
  if (state === 'not run') return { text, tone };
  if (state === 'failed') return { text, icon: 'failure', tone };
  return { text, icon: 'cancelled', tone };
}

/**
 * ONE STEP, AND WHAT IT DID UNDER IT.
 *
 * A step that stands for several changes at once — a code block that wrote its own
 * files — keeps ONE mark on the chronology and hangs its changes under it, sharing
 * that mark's left edge and indented from it. Not a card, not a second rail: the
 * group is the indent, exactly as the terminal draws it.
 *
 * The depth is HARD. Three levels — the step, the change, the paths the change
 * touched — is the whole tree either surface will draw, because a fourth is a file
 * tree printed into a chronology and nothing on this axis is worth that.
 */
/** The containing trace resolves only attachments belonging to this transcript. */
export const ActivityAttachmentContext = createContext<((id: string) => ReactNode) | null>(null);
