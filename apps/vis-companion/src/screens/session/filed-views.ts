import type { TranscriptStep, TranscriptTurn } from '../../lib/types';
import { rowId } from './turn-data';

/** Does a transcript hold the record artifact of the closed live view `viewId`? */
export function transcriptShowsRecord(turns: readonly TranscriptTurn[] | null | undefined, viewId: string): boolean {
  return (
    !!viewId &&
    !!turns?.some((turn) =>
      turn.steps?.some((step) => step.attachments?.some((entry) => entry.view_id === viewId)),
    )
  );
}

export type FiledView = { viewId: string; turnId: string; seq: number; step: TranscriptStep };

/** A stored view record can arrive before a transcript read includes it. */
export function addFiledView<T extends { steps?: TranscriptStep[] }>(turn: T, { step: filed, viewId }: FiledView): T {
  const steps = turn.steps ?? [];
  if (steps.some((step) => step.attachments?.some((row) => row.view_id === viewId))) return turn;
  const held = steps.find((step) => (filed.id && step.id === filed.id) || step.position === filed.position);
  if (held?.id && filed.id && held.id !== filed.id) return turn;
  const added = filed.attachments?.filter((row) => row.view_id === viewId) ?? [];
  if (!held) return { ...turn, steps: [...steps, { ...filed, attachments: added }].sort((a, b) => (a.position ?? 0) - (b.position ?? 0)) };
  return added.length ? { ...turn, steps: steps.map((step) => step === held
    ? { ...step, attachments: [...(step.attachments ?? []), ...added] } : step) } : turn;
}

export function applyFiledViews(turns: TranscriptTurn[], records: ReadonlyMap<string, FiledView>): TranscriptTurn[] {
  const next = turns.map((turn) => {
    let row = turn;
    for (const record of records.values()) {
      if (rowId(turn) === record.turnId) row = addFiledView(row, record);
    }
    return row;
  });
  return next.some((row, i) => row !== turns[i]) ? next : turns;
}
