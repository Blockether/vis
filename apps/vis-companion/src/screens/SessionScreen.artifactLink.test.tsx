// @vitest-environment jsdom
import { attached } from '../lib/attach-test-fixture';
import { act, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { renderSessionScreen, subscriptionHub, turnRow, turnStep } from './session-screen-harness';
import { stepRevisions } from '../dev/story-steps';
import type { Step, TurnSteps } from '../lib/wire.generated';
import { iterationAttachment } from '../test-wire';

const ATTACHMENT_ID = '8e3a587d-232c-497d-a290-7d16cfcf0e02';
const DIFF_ID = '7f477ec2-2c01-49bc-88eb-d0d7186179cf';
const row = turnRow({
  turn_id: 'turn-1',
  request: 'Show me the preview',
  status: 'completed',
  created_at: Date.now(),
  content: [
    {
      id: 'answer',
      type: 'prose',
      markdown: `[Zobacz podgląd mobilny](attachment://${ATTACHMENT_ID})`,
    },
  ],
  steps: [
    turnStep('turn-1', 1, {
      status: 'done',
      attachments: [
        iterationAttachment({
          index: 0,
          iteration_id: 'iteration-1',
          attachment_id: ATTACHMENT_ID,
          kind: 'image',
          filename: 'mobile-preview.png',
          media_type: 'image/png',
          size: 1024,
        }),
      ],
    }),
  ],
});
const preview = row.steps[0].attachments![0];

/** The reader fetches the object URL of the document. */
const documentText = (text: string) => vi.stubGlobal('fetch', vi.fn(async () => new Response(text)));
afterEach(() => vi.unstubAllGlobals());

// User report: tapping a preview link in an answer invoked an unsupported browser
// scheme, so the artifacts surface and the requested preview both stayed closed.
describe('an attachment link in an answer', () => {
  it("opens that artifact directly in the session's artifacts surface", async () => {
    const sessionArtifacts = vi.fn(async () => []);
    renderSessionScreen({
      client: {
        cachedTranscript: () => [row],
        transcript: () => Promise.resolve([row]),
        sessionArtifacts,
      },
    });

    const link = await screen.findByRole('button', { name: 'Zobacz podgląd mobilny' });
    expect(sessionArtifacts).not.toHaveBeenCalled();
    await userEvent.click(link);
    expect(sessionArtifacts).toHaveBeenCalledOnce();

    expect(
      screen.getByRole('region', { name: 'Artifacts produced by the model' }),
    ).toBeInTheDocument();
    expect(screen.getByRole('dialog', { name: 'mobile-preview.png' })).toBeInTheDocument();
  });
  // #193: a report generated in the TUI arrives as a durable session attachment.
  it.each(['attachment://', 'attachment:'])('opens a linked Markdown report using %s', async (scheme) => {
    const reportRow = {
      ...row,
      content: [
        {
          id: 'answer',
          type: 'prose',
          markdown: `[Report](${scheme}${ATTACHMENT_ID})`,
        },
      ],
      steps: [
        {
          ...row.steps[0],
          attachments: [
            {
              ...preview,
              kind: 'file',
              filename: 'report.md',
              media_type: 'text/markdown',
            },
          ],
        },
      ],
    };
    renderSessionScreen({
      client: {
        cachedTranscript: () => [reportRow],
        transcript: () => Promise.resolve([reportRow]),
        sessionArtifacts: () => Promise.resolve([]),
        attachmentUrl: async () => 'blob:report',
        attachmentBlob: async () =>
          new Blob(['# Durable report\n\nAvailable after the host file moves.'], {
            type: 'text/markdown',
          }),
      },
    });
    documentText('# Durable report\n\nAvailable after the host file moves.');
    await userEvent.click(await screen.findByRole('button', { name: 'Report' }));
    await waitFor(() => {
      const preview = screen.getByRole('dialog', { name: 'report.md' });
      expect(within(preview).getByText('Available after the host file moves.')).toBeInTheDocument();
    });
  });
  it('opens a patch named inside a report without changing the application route', async () => {
    const reportRow = {
      ...row,
      content: [{ id: 'answer', type: 'prose', markdown: `[Report](attachment://${ATTACHMENT_ID})` }],
      steps: [
        {
          ...row.steps[0],
          attachments: [
            {
              ...preview,
              kind: 'file',
              filename: 'IMPLEMENTATION-ungroup-hover-hint.md',
              media_type: 'text/markdown',
            },
            {
              index: 1,
              iteration_id: 'iteration-1',
              attachment_id: DIFF_ID,
              kind: 'file',
              filename: 'ungroup-hover-hint.patch',
              media_type: 'text/x-diff',
              size: 1024,
            },
          ],
        },
      ],
    };
    renderSessionScreen({
      client: {
        cachedTranscript: () => [reportRow],
        transcript: () => Promise.resolve([reportRow]),
        sessionArtifacts: () => Promise.resolve([]),
        attachmentUrl: async () => 'blob:artifact',
        attachmentBlob: async (_sid: string, _iteration: string, index: number) =>
          new Blob([
            index === 0
              ? '# Report\n\n[Review diff](ungroup-hover-hint.patch)'
              : '--- a/a.txt\n+++ b/a.txt\n@@ -1 +1 @@\n-old\n+new\n',
          ]),
      },
    });

    documentText('# Report\n\n[Review diff](ungroup-hover-hint.patch)');
    await userEvent.click(await screen.findByRole('button', { name: 'Report' }));
    const review = await screen.findByRole('button', { name: 'Review diff' });
    expect(review.closest('[role="dialog"]')).toHaveAccessibleName('IMPLEMENTATION-ungroup-hover-hint.md');
    await userEvent.click(review);

    expect(
      screen.getByRole('region', { name: 'Artifacts produced by the model' }),
    ).toBeInTheDocument();
    await waitFor(() => {
      expect(
        screen.queryByRole('dialog', { name: 'IMPLEMENTATION-ungroup-hover-hint.md' }),
      ).toBeNull();
      expect(
        screen.getByRole('dialog', { name: 'ungroup-hover-hint.patch' }),
      ).toBeInTheDocument();
    });
  });
});

/** The step read of `turn-1` that answers with `step`. */
const stepsWith = (step: Step): TurnSteps => ({ turn_id: 'turn-1', revisions: stepRevisions([step]), steps: [step] });

it('keeps a late view record after an older transcript read settles', async () => {
  const subscriptions = subscriptionHub();
  const before = { ...row, steps: [{ ...row.steps[0], attachments: [] }] };
  const recorded = stepsWith({ ...row.steps[0], revision: 2,
    attachments: [{ ...preview, view_id: 'late-view',
      media_type: 'application/vnd.vis.live+ndjson', filename: 'Late Scan.live.ndjson' }] });
  let finish: (value: [typeof before]) => void = () => {};
  const pending = new Promise<[typeof before]>((resolve) => { finish = resolve; });
  const transcript = vi.fn(() => pending);
  const readTurnSteps = vi.fn(async () => recorded);
  renderSessionScreen({client: {
    cachedTranscript: () => [before], transcriptIfMoved: transcript, readTurnSteps,
  }, subscriptions});
  await waitFor(() => expect(transcript).toHaveBeenCalled());
  await act(async () => subscriptions.emit({type: 'view.close', kind: 'live',
    view_id: 'late-view', record_turn_id: row.turn_id, seq: 7}));
  await screen.findByRole('button', { name: 'Open run Late Scan' });
  await act(async () => finish([before]));
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
});

function mountFiledViewTrace(isPending = false) {
  const subscriptions = subscriptionHub();
  const before = { ...row, steps: [{ ...row.steps[0], attachments: [] }] };
  const recorded = stepsWith({ ...row.steps[0], revision: 2,
    attachments: [{ ...preview, view_id: 'late-view',
      media_type: 'application/vnd.vis.live+ndjson', filename: 'Late Scan.live.ndjson' }] });
  let finish: (value: typeof recorded) => void = () => {};
  const pending = new Promise<typeof recorded>((resolve) => { finish = resolve; });
  const liveViews = vi.fn(async () => []);
  const readTurnSteps = vi.fn(async (_sid: string, _turnId: string, _positions: undefined, signal: AbortSignal) =>
    isPending ? Promise.race([pending, new Promise<never>((_, reject) => {
      signal.addEventListener('abort', () => reject(signal.reason));
    })]) : recorded);
  renderSessionScreen({ client: { cachedTranscript: () => [before], liveViews, readTurnSteps }, subscriptions });
  const close = {
    type: 'view.close', kind: 'live', session_id: 's1', seq: 10,
    view_id: 'late-view', record_turn_id: row.turn_id,
  } as const;
  return { subscriptions, liveViews, readTurnSteps, close, finish: () => finish(recorded) };
}

it('reads a filed record from a missed close below the attach sequence', async () => {
  const { subscriptions, liveViews, readTurnSteps, close } = mountFiledViewTrace();
  // The initial cold attach already includes the live views. A warm replay must
  // file the missed close without taking another snapshot.
  await waitFor(() => expect(liveViews).toHaveBeenCalledOnce());
  await act(async () => subscriptions.emit(attached('s1', { seq: 11, reset: false, missed: [close] })));
  expect(liveViews).toHaveBeenCalledOnce();
  expect(readTurnSteps).toHaveBeenCalledOnce();
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
});

it('reads one filed record when a close is replayed during and after its first read', async () => {
  const { subscriptions, readTurnSteps, close, finish } = mountFiledViewTrace(true);
  await act(async () => {
    subscriptions.emit(close);
    subscriptions.emit(close);
  });
  expect(readTurnSteps).toHaveBeenCalledOnce();
  await act(async () => finish());
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
  await act(async () => subscriptions.emit(close));
  expect(readTurnSteps).toHaveBeenCalledOnce();
});

it('retries a replayed close after the trace and fallback fail', async () => {
  const subscriptions = subscriptionHub();
  const before = { ...row, steps: [{ ...row.steps[0], attachments: [] }] };
  const recorded = stepsWith({ ...row.steps[0], revision: 2,
    attachments: [{ ...preview, view_id: 'late-view',
      media_type: 'application/vnd.vis.live+ndjson', filename: 'Late Scan.live.ndjson' }] });
  const readTurnSteps = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValueOnce(recorded);
  const openingTranscript = vi.fn().mockRejectedValueOnce(new Error('offline'));
  renderSessionScreen({ client: { cachedTranscript: () => [before], readTurnSteps, openingTranscript }, subscriptions });
  const close = { type: 'view.close', kind: 'live', session_id: 's1', seq: 10,
    view_id: 'late-view', record_turn_id: row.turn_id } as const;
  await act(async () => subscriptions.emit(close));
  expect(openingTranscript).toHaveBeenCalledOnce();
  expect(readTurnSteps).toHaveBeenCalledOnce();
  await act(async () => subscriptions.emit(attached('s1', { seq: 9 })));
  await act(async () => subscriptions.emit(close));
  expect(readTurnSteps).toHaveBeenCalledTimes(2);
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
});

it('reads a different record when a rewound gateway reuses a close sequence', async () => {
  const { subscriptions, readTurnSteps, close } = mountFiledViewTrace();
  await act(async () => subscriptions.emit(close));
  expect(readTurnSteps).toHaveBeenCalledOnce();
  await act(async () => {
    subscriptions.emit(attached('s1', { seq: 9 }));
  });
  await act(async () => subscriptions.emit({...close, view_id: 'another-view'}));
  expect(readTurnSteps).toHaveBeenCalledTimes(2);
});

it('does not share a read between different views with the same turn and sequence', async () => {
  const { subscriptions, readTurnSteps, close, finish } = mountFiledViewTrace(true);
  await act(async () => {
    subscriptions.emit(close);
    subscriptions.emit({ ...close, view_id: 'another-view' });
  });
  expect(readTurnSteps).toHaveBeenCalledTimes(2);
  await act(async () => finish());
});

it('starts a new read for the same close key after a reset', async () => {
  const { subscriptions, readTurnSteps, close, finish } = mountFiledViewTrace(true);
  await act(async () => subscriptions.emit(close));
  const firstSignal = readTurnSteps.mock.calls[0][3];
  await act(async () => {
    subscriptions.emit(attached('s1', { seq: 9 }));
    subscriptions.emit(close);
  });
  expect(firstSignal.aborted).toBe(true);
  expect(readTurnSteps).toHaveBeenCalledTimes(2);
  await act(async () => finish());
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
  await act(async () => subscriptions.emit(close));
  expect(readTurnSteps).toHaveBeenCalledTimes(2);
});

it('recovers a failed record read on a resume after the delivered close', async () => {
  const subscriptions = subscriptionHub();
  const before = { ...row, steps: [{ ...row.steps[0], attachments: [] }] };
  const recorded = stepsWith({ ...row.steps[0], revision: 2,
    attachments: [{ ...preview, view_id: 'late-view',
      media_type: 'application/vnd.vis.live+ndjson', filename: 'Late Scan.live.ndjson' }] });
  const readTurnSteps = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValue(recorded);
  const openingTranscript = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValue([before]);
  renderSessionScreen({ client: { cachedTranscript: () => [before], readTurnSteps, openingTranscript }, subscriptions });
  await act(async () => subscriptions.emit({type: 'view.close', kind: 'live', session_id: 's1', seq: 10,
    view_id: 'late-view', record_turn_id: row.turn_id}));
  expect(openingTranscript).toHaveBeenCalledOnce();
  expect(readTurnSteps).toHaveBeenCalledOnce();
  // The SSE transport has acknowledged frame 10. Normal resume is exclusive, so it will not send frame 10 again.
  await act(async () => subscriptions.emit(attached('s1', { seq: 10, reset: false })));
  expect(readTurnSteps).toHaveBeenCalledTimes(2);
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
});

it('does not restart the retries of a close whose reads all failed when the close is replayed', async () => {
  const subscriptions = subscriptionHub();
  const readTurnSteps = vi.fn().mockRejectedValue(new Error('offline'));
  const openingTranscript = vi.fn().mockRejectedValue(new Error('offline'));
  renderSessionScreen({ client: { cachedTranscript: () => [row], readTurnSteps, openingTranscript }, subscriptions });
  const close = {type: 'view.close', kind: 'live', session_id: 's1', seq: 10, view_id: 'late-view', record_turn_id: row.turn_id};
  await act(async () => subscriptions.emit(close));
  for (let ready = 0; ready < 6; ready++) {
    await act(async () => subscriptions.emit(attached('s1', { seq: 10, reset: false })));
  }
  expect(readTurnSteps).toHaveBeenCalledTimes(5);
  await act(async () => subscriptions.emit(close));
  expect(readTurnSteps).toHaveBeenCalledTimes(5);
});
