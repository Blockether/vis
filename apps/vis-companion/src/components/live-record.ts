import { liveRecordFromText, type LiveRecord } from '../lib/live-view';

/** Under this, the whole record is folded patch by patch — the honest replay. */
export const LIVE_RECORD_FOLD_LIMIT = 1_000_000;

/** One bounded archive-selection trailer plus the ordinary final view. */
export const LIVE_RECORD_EDGE = 1_250_000;

/**
 * The engine's closed `live-reasons`, in the words a person uses for them. A normal
 * finish says nothing: the view already shows its end. An
 * unknown reason is shown VERBATIM rather than swallowed: a vocabulary that grew
 * in the engine must not read as "ended" on the phone.
 */
const REASON_WORDS: Record<string, string> = {
  completed: '',
  interrupted: 'stopped by hand',
  timeout: 'timed out',
  undeliverable: 'lost its surface',
  failed: 'failed',
  superseded: 'superseded',
};

/** How the run ended, and the comment whoever stopped it left. */
export function liveVerdictLine(record: LiveRecord): string {
  const reason = record.reason ?? '';
  const word = reason
    ? (REASON_WORDS[reason] ?? reason)
    : record.is_completed
      ? ''
      : 'still recording';
  if (!record.note) return word;
  return word ? `${word} — ${record.note}` : record.note;
}

/** The first COMPLETE line of a slice taken from the head of a record. */
function firstLine(head: string): string {
  const cut = head.indexOf('\n');
  return cut < 0 ? head : head.slice(0, cut);
}

/** The last COMPLETE line of a slice taken from the tail of a record. */
function lastLine(tail: string): string {
  const lines = tail.split('\n').filter((line) => line.trim() !== '');
  return lines.length > 1 ? lines[lines.length - 1] : '';
}

/**
 * The record folded from its two ENDS — what a long run is read as. Pure, so the
 * decision "the verdict is the picture" is testable without a byte of network.
 */
export function liveRecordFromEdges(head: string, tail: string): LiveRecord | null {
  return liveRecordFromText(`${firstLine(head)}\n${lastLine(tail)}`);
}

/** The record behind one artifact URL, read whole or at its edges by SIZE. */
export async function readLiveRecord(url: string, signal?: AbortSignal): Promise<LiveRecord | null> {
  const response = await fetch(url, { signal });
  if (!response.ok) throw new Error(`live record ${response.status}`);
  const blob = await response.blob();
  if (blob.size <= LIVE_RECORD_FOLD_LIMIT) {
    return liveRecordFromText(await blob.text());
  }
  const [head, tail] = await Promise.all([
    blob.slice(0, LIVE_RECORD_EDGE).text(),
    blob.slice(Math.max(0, blob.size - LIVE_RECORD_EDGE)).text(),
  ]);
  return liveRecordFromEdges(head, tail);
}

/**
 * The run's own NAME, out of the file the close filed it under. The engine
 * names the record after the view's title (`release.live.ndjson`), so the row
 * says what ran rather than what the file is called.
 */
export function liveRunName(filename?: string | null): string {
  const name = filename ?? '';
  return name.replace(/\.live\.ndjson$/i, '') || 'run';
}
