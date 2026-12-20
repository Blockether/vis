import { useEffect, useMemo } from 'react';
import { GatewayError } from '../../lib/gateway';
import type { TranscriptAttachment } from '../../lib/types';
import { onWake } from '../../lib/wake';
import type { SessionParts } from './model';
import {
  RECORDING_EVENT_SAFETY_READ_MS, RECORDING_READS, overlayRecordingMetadata, recordingAwaitsGateway,
  recordingAwaitsWords, recordingReadDelay, recordingRows, runningRecordingsPending,
} from './recording-data';

/** At most one delayed read may be waiting for each recording request. */
function recordingRetry() {
  let timer: number | undefined;
  const cancel = () => {
    window.clearTimeout(timer);
    timer = undefined;
  };
  return {
    cancel,
    pending: () => timer !== undefined,
    schedule(refresh: () => Promise<void>, delay: number) {
      cancel();
      timer = window.setTimeout(() => {
        timer = undefined;
        void refresh();
      }, delay);
    },
  };
}

export function useRecordingUpdates({
  route: { client, sid },
  conversation: { turns },
  turnState: { connected, runningTurn, attachmentRows, recordingMetadata, rememberAttachmentRows, turnsRef },
  voiceCapabilities: { capabilities },
  visibleTurns: { runningTurnId },
  appViews: { liveViews },
}: Pick<SessionParts,
  'route' | 'conversation' | 'turnState' | 'voiceCapabilities' | 'visibleTurns' | 'appViews'
>) {
  const watching = liveViews.at(-1)?.title ?? null;
  // The sender's own copy of a recording has its bytes but not the local transcript
  // the gateway started at upload. Revalidate while that transcript is pending; the
  // player below keeps its DOM identity while only the words underneath catch up.
  const receivesAttachmentUpdates = connected && capabilities?.attachment_update_event === 'turn.attachment_updated';
  const runningTurnAttachments = useMemo(() => runningTurnId ? overlayRecordingMetadata(
    recordingRows(attachmentRows.get(runningTurnId), runningTurn?.attachments),
    recordingMetadata.get(runningTurnId),
  ) : undefined, [attachmentRows, recordingMetadata, runningTurnId, runningTurn?.attachments]);
  const runningTurnHasPendingRecording = runningTurnAttachments?.some(recordingAwaitsGateway) ?? false;
  const runningTurnNeedsAttachmentRefresh = !runningTurnAttachments?.length || runningTurnHasPendingRecording;
  useEffect(() => {
    if (!runningTurnId || !runningTurnNeedsAttachmentRefresh) return;
    const controller = new AbortController();
    let cancelled = false;
    const retry = recordingRetry();
    // An older gateway never sends a duration: stop asking for it after a bound.
    let reads = 0;
    const applyRows = (rows: TranscriptAttachment[]) => {
      if (cancelled) return;
      rememberAttachmentRows(runningTurnId, rows);
      reads += 1;
      // A read just before the turn lands has no durable ID yet. An outcome
      // present at insert does not send an event, so give that read a safety retry.
      const beforeInsert = receivesAttachmentUpdates && runningTurnHasPendingRecording &&
        !rows.some((row) => row.id) && reads < RECORDING_READS;
      if (beforeInsert || runningRecordingsPending(rows, reads)) {
        retry.schedule(refresh, receivesAttachmentUpdates ? RECORDING_EVENT_SAFETY_READ_MS : 1000);
      }
    };
    const refresh = async () => {
      try {
        applyRows(await client.fetchTurnAttachments(sid, runningTurnId, controller.signal, true));
      } catch {
        // A reconnect or transcript reload gets another chance; the recording remains playable.
      }
    };
    void refresh();
    return () => {
      cancelled = true;
      controller.abort();
      retry.cancel();
    };
  }, [client, sid, runningTurnId, runningTurnNeedsAttachmentRefresh, runningTurnHasPendingRecording, receivesAttachmentUpdates, rememberAttachmentRows]);

  // A recording can finish after its turn, or while this screen is closed.
  // Use the transcript to start recovery. The bounded row cache can evict a
  // result; that must not start a new read loop for the evicted turn.
  const pendingRecordingTurns = turns
    .filter((turn) => turn.turn_id !== runningTurnId && turn.attachments?.some(recordingAwaitsGateway))
    .map((turn) => turn.turn_id)
    .join('|');
  useEffect(() => {
    if (!pendingRecordingTurns) return;
    const controller = new AbortController();
    const retry = recordingRetry();
    let remaining = pendingRecordingTurns.split('|');
    // Check once for outcomes that were already stored when the turn landed.
    // With a live stream, further reads are only a safety net for lost events.
    // Older gateways still need the fast backoff loop.
    let attempt = 0;
    let reading = false;
    // A transcript row can be without bytes. It must not replace a copy that has them.
    const pending = new Set(remaining);
    for (const turn of turnsRef.current) {
      if (
        pending.has(turn.turn_id) &&
        turn.attachments?.length &&
        !client.cachedSentAttachments(sid, turn.turn_id)?.length
      ) {
        client.rememberSentAttachments(sid, turn.turn_id, turn.attachments);
      }
    }
    const refresh = async () => {
      if (document.visibilityState === 'hidden') return;
      attempt += 1;
      reading = true;
      // `null` is a failed read, which earns another try; a 404 is a turn that is gone.
      const updates = await Promise.all(
        remaining.map(async (id): Promise<readonly [string, TranscriptAttachment[] | null]> => {
          try {
            return [
              id,
              await client.fetchTurnAttachments(sid, id, controller.signal, true),
            ] as const;
          } catch (error) {
            return [id, error instanceof GatewayError && error.status === 404 ? [] : null] as const;
          }
        }),
      );
      reading = false;
      if (controller.signal.aborted) return;
      for (const [id, rows] of updates) {
        if (rows) rememberAttachmentRows(id, rows);
      }
      remaining = updates
        .filter(
          ([, rows]) => rows === null || rows.some(recordingAwaitsGateway),
        )
        .map(([id]) => id);
      const wordsPending = updates.some(([, rows]) => rows === null || rows.some(recordingAwaitsWords));
      if (remaining.length && attempt < RECORDING_READS)
        retry.schedule(refresh, receivesAttachmentUpdates
          ? RECORDING_EVENT_SAFETY_READ_MS
          : recordingReadDelay(attempt, wordsPending));
    };
    void refresh();
    // A wake resumes a paused or spent loop with a fresh budget.
    const stopWake = onWake(() => {
      if (!remaining.length || retry.pending() || reading) return;
      attempt = 0;
      void refresh();
    });
    return () => {
      controller.abort();
      stopWake();
      retry.cancel();
    };
  }, [client, sid, pendingRecordingTurns, receivesAttachmentUpdates, rememberAttachmentRows, turnsRef]);

  return { watching, runningTurnAttachments };
}
