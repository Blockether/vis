import { createContext, type ReactNode } from 'react';
import type { ActivityProjection } from '../lib/activity';

/** One counter in the margin: the words, and the tone that repeats them. */
export interface ActivityCostPart {
  readonly text: string;
  readonly icon?: 'failure' | 'mutation' | 'observation' | 'verification' | 'command' | 'external';
  readonly short?: string;
  readonly running?: number;
  /** Empty for the margin's own ink — a count that needs no colour to be read. */
  readonly tone: string;
}

// Local shell jobs also carry the external signal. Count a job once across
// receipts, even if a later read or wait shares its handle. Without a handle
// two identical commands can be distinct runs.
export function activityCostParts(activity?: ActivityProjection): readonly ActivityCostPart[] {
  const handles = new Set<string>();
  const counts = { mutation: 0, observation: 0, verification: 0, command: 0, external: 0 };
  for (const row of activity?.rows ?? []) {
    const signal = row.signal;
    if (signal === 'external' && row.presenter === 'shell') {
      const handle = row.handle_id ?? row.presentation?.handle_id;
      if (handle) handles.add(handle);
      else counts.command++;
    } else if (signal === 'mutation' || signal === 'observation' ||
               signal === 'verification' || signal === 'external') {
      counts[signal]++;
    }
  }
  counts.command += handles.size;
  const parts: ActivityCostPart[] = [];
  function add(icon: keyof typeof counts, tone: string) {
    const count = counts[icon];
    if (!count) return;
    const plural = count === 1 || icon === 'external' ? '' : 's';
    parts.push({ icon, text: `${count} ${icon}${plural}`, tone });
  }
  add('mutation', 'text-accent-ink');
  add('observation', 'text-code-syntax-keyword');
  add('verification', '');
  add('command', 'text-code-syntax-special');
  add('external', 'text-code-syntax-special');
  return parts;
}

/** The phone's word for each run state, a prefix of the whole word. */
const STATE_SHORT = { running: 'run', failed: 'fail', cancelled: 'canc' } as const;

export function activityStatePart(
  count: number,
  state: keyof typeof STATE_SHORT,
  tone = '',
): ActivityCostPart {
  const text = `${count} ${state}`;
  if (state === 'running') return { running: count, text, tone };
  if (state === 'failed') return { text, icon: 'failure', tone };
  return { text, short: `${count} ${STATE_SHORT[state]}`, tone };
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

export interface ActivityHistorySource {
  load: (
    id: string,
    after: number,
    query: string,
    signal: AbortSignal,
  ) => Promise<ActivityProjection>;
  exportText?: (id: string, revision: number, signal: AbortSignal) => Promise<string>;
}

/** SessionScreen owns authenticated retrieval; stories replace only this boundary. */
export const ActivityHistoryContext = createContext<ActivityHistorySource | null>(null);
