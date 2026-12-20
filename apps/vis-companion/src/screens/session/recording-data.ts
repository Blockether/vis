import type { TranscriptAttachment } from '../../lib/types';

/** Reads of a pending recording's transcription before it waits for a wake: about 7.5 minutes. */
export const RECORDING_READS = 20;

/** The wait between reads of a recording that waits only for its duration and waveform. */
const RECORDING_MEASURES_READ_MS = 2000;

export const RECORDING_EVENT_SAFETY_READ_MS = 60_000;

const ATTACHMENT_ROW_CACHE_LIMIT = 8;

/**
 * The wait after read `attempt` of a pending recording: 1, 2, 4 … 30 s while words
 * are pending. The compactor measures a 45-minute memo in about 3 s, so a recording
 * that waits only for its measures is read every 2 s.
 */
export function recordingReadDelay(attempt: number, wordsPending: boolean): number {
  return wordsPending ? Math.min(30_000, 1000 * 2 ** (attempt - 1)) : RECORDING_MEASURES_READ_MS;
}

/** A recording whose words the gateway is still making. */
export function recordingAwaitsWords(row: TranscriptAttachment): boolean {
  return (
    !!row.media_type?.startsWith('audio/') &&
    !row.transcription?.trim() &&
    (!row.transcription_status || row.transcription_status === 'pending')
  );
}

/** A recording that has no words yet, or no duration and waveform from the compactor yet. */
export function recordingAwaitsGateway(row: TranscriptAttachment): boolean {
  return recordingAwaitsWords(row) || (!!row.media_type?.startsWith('audio/') && row.duration == null);
}

/** Keep fields an earlier read did not see. */
function mergeRecordingRow(row: TranscriptAttachment, current: TranscriptAttachment): TranscriptAttachment {
  const measured = current.duration != null && row.duration == null;
  const transcriptionReady = !row.transcription && (
    !!current.transcription || (recordingAwaitsWords(row) && !recordingAwaitsWords(current))
  );
  if (!measured && !transcriptionReady) return row;
  const { transcription, transcription_segments, transcription_status } = transcriptionReady ? current : row;
  return { ...(measured ? current : row), transcription, transcription_segments, transcription_status };
}

/** Keep data a transcript read found that an earlier metadata read did not. */
export function recordingRows(
  read: TranscriptAttachment[] | undefined,
  stored: TranscriptAttachment[] | undefined,
): TranscriptAttachment[] | undefined {
  if (!read?.length || !stored?.length) return read ?? stored;
  return read.map((row) => {
    const current = row.id && stored.find((item) => item.id === row.id);
    return current ? mergeRecordingRow(row, current) : row;
  });
}

/** Keep the byte-free read for a loaded turn even after the recent cache drops its rows. */
export function overlayRecordingMetadata(
  rows: TranscriptAttachment[] | undefined,
  recordings: TranscriptAttachment[] | undefined,
): TranscriptAttachment[] | undefined {
  if (!recordings?.length) return rows;
  if (!rows?.length) return recordings;
  let slot = 0;
  return rows.map((row) => {
    if (!row.media_type.startsWith('audio/')) return row;
    const candidate = recordings[slot++];
    const recording = recordings.find((item) => row.id && item.id === row.id) ??
      (candidate?.filename === row.filename ? candidate : undefined);
    if (!recording) return row;
    return mergeRecordingRow(recording, row);
  });
}

/** Retain metadata for loaded turns and a small window of turns not yet in history. */
export function trimRecordingMetadata(
  rows: ReadonlyMap<string, TranscriptAttachment[]>,
  heldTurns: ReadonlySet<string | undefined>,
): ReadonlyMap<string, TranscriptAttachment[]> {
  const outside = [...rows.keys()].filter((tid) => !heldTurns.has(tid));
  if (outside.length <= ATTACHMENT_ROW_CACHE_LIMIT) return rows;
  const next = new Map(rows);
  for (const tid of outside.slice(0, -ATTACHMENT_ROW_CACHE_LIMIT)) next.delete(tid);
  return next;
}

type AttachmentRows = ReadonlyMap<string, TranscriptAttachment[]>;

export interface AttachmentRowCache {
  scope: ReadonlySet<string | undefined>;
  recent: AttachmentRows;
  metadata: AttachmentRows;
}

/** Retain attachment reads across a stale transcript read or the turn handover. */
export function rememberRows(held: AttachmentRowCache, tid: string, rows: TranscriptAttachment[]): AttachmentRowCache {
  const recent = new Map(held.recent);
  recent.delete(tid);
  recent.set(tid, rows);
  if (recent.size > ATTACHMENT_ROW_CACHE_LIMIT) recent.delete(recent.keys().next().value!);
  const recordings = rows.filter((row) => row.id && row.media_type?.startsWith('audio/'))
    .map(({ base64: _base64, ...row }) => row);
  if (!recordings.length) return { ...held, recent };
  const metadata = new Map(held.metadata);
  metadata.delete(tid);
  metadata.set(tid, recordingRows(recordings, held.metadata.get(tid)) ?? recordings);
  return { ...held, recent, metadata: trimRecordingMetadata(metadata, held.scope) };
}

/** Whether the running turn reads its rows again after read number `reads`. */
export function runningRecordingsPending(rows: TranscriptAttachment[], reads: number): boolean {
  return rows.some(recordingAwaitsWords) || (reads < RECORDING_READS && rows.some(recordingAwaitsGateway));
}
