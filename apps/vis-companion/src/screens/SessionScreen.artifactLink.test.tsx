// @vitest-environment jsdom
import { act, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it, vi } from 'vitest';

import { renderSessionScreen, subscriptionHub } from './session-screen-harness';
import { DIFF_MEDIA } from '../lib/artifacts';
import diffFixture from '../../../../packages/vis-contract/resources/vis-contract/fixtures/diff.json';

const ATTACHMENT_ID = '8e3a587d-232c-497d-a290-7d16cfcf0e02';
const DIFF_ID = '7f477ec2-2c01-49bc-88eb-d0d7186179cf';
const row = {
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
  iterations: [
    {
      id: 'iteration-1',
      attachments: [
        {
          index: 0,
          iteration_id: 'iteration-1',
          attachment_id: ATTACHMENT_ID,
          kind: 'image',
          filename: 'mobile-preview.png',
          media_type: 'image/png',
          size: 1024,
        },
      ],
    },
  ],
};

// User report: tapping a preview link in an answer invoked an unsupported browser
// scheme, so the artifacts surface and the requested preview both stayed closed.
describe('an attachment link in an answer', () => {
  it("opens that artifact directly in the session's artifacts surface", async () => {
    renderSessionScreen({
      client: {
        cachedTranscript: () => [row],
        transcript: () => Promise.resolve([row]),
        sessionArtifacts: () => Promise.resolve([]),
      },
    });

    await userEvent.click(await screen.findByRole('button', { name: 'Zobacz podgląd mobilny' }));

    expect(
      screen.getByRole('region', { name: 'Artifacts produced by the model' }),
    ).toBeInTheDocument();
    expect(screen.getByRole('dialog', { name: 'mobile-preview.png' })).toBeInTheDocument();
  });
  // #193: a report generated in the TUI arrives as a durable session attachment.
  it('opens a linked Markdown report using the attachment reader', async () => {
    const reportRow = {
      ...row,
      content: [
        {
          id: 'answer',
          type: 'prose',
          markdown: `[Report](attachment://${ATTACHMENT_ID})`,
        },
      ],
      iterations: [
        {
          ...row.iterations[0],
          attachments: [
            {
              ...row.iterations[0].attachments[0],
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
    await userEvent.click(await screen.findByRole('button', { name: 'Report' }));
    await waitFor(() => {
      const preview = screen.getByRole('dialog', { name: 'report.md' });
      expect(within(preview).getByText('Available after the host file moves.')).toBeInTheDocument();
    });
  });
  it('opens a diff named inside a report without changing the application route', async () => {
    const reportRow = {
      ...row,
      content: [{ id: 'answer', type: 'prose', markdown: `[Report](attachment://${ATTACHMENT_ID})` }],
      iterations: [
        {
          ...row.iterations[0],
          attachments: [
            {
              ...row.iterations[0].attachments[0],
              kind: 'file',
              filename: 'IMPLEMENTATION-ungroup-hover-hint.md',
              media_type: 'text/markdown',
            },
            {
              index: 1,
              iteration_id: 'iteration-1',
              attachment_id: DIFF_ID,
              kind: 'file',
              filename: 'DIFF-ungroup-hover-hint.json',
              media_type: DIFF_MEDIA,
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
              ? '# Report\n\n[Review diff](DIFF-ungroup-hover-hint.json)'
              : JSON.stringify(diffFixture),
          ]),
      },
    });

    await userEvent.click(await screen.findByRole('button', { name: 'Report' }));
    const report = await screen.findByRole('dialog', {
      name: 'IMPLEMENTATION-ungroup-hover-hint.md',
    });
    await userEvent.click(await within(report).findByRole('button', { name: 'Review diff' }));

    expect(
      screen.getByRole('region', { name: 'Artifacts produced by the model' }),
    ).toBeInTheDocument();
    await waitFor(() => {
      expect(
        screen.queryByRole('dialog', { name: 'IMPLEMENTATION-ungroup-hover-hint.md' }),
      ).toBeNull();
      expect(
        screen.getByRole('dialog', { name: 'DIFF-ungroup-hover-hint.json' }),
      ).toBeInTheDocument();
    });
  });
});

it('keeps a late view record after an older transcript read settles', async () => {
  const subscriptions = subscriptionHub();
  const before = { ...row, iterations: [{ ...row.iterations[0], position: 0, attachments: [] }] };
  const recorded = [{ ...row.iterations[0], position: 0,
    attachments: [{ ...row.iterations[0].attachments[0], view_id: 'late-view',
      media_type: 'application/vnd.vis.live+ndjson', filename: 'Late Scan.live.ndjson' }] }];
  let finish: (value: [typeof before]) => void = () => {};
  const pending = new Promise<[typeof before]>((resolve) => { finish = resolve; });
  const transcript = vi.fn(() => pending);
  const filedViewTrace = vi.fn(async () => recorded);
  renderSessionScreen({client: {
    cachedTranscript: () => [before], transcript, filedViewTrace,
  }, subscriptions});
  await act(async () => subscriptions.emit({type: 'event.elided', event_type: 'replay', reason: 'replay_unavailable'}));
  await waitFor(() => expect(transcript).toHaveBeenCalled());
  await act(async () => subscriptions.emit({type: 'view.close', kind: 'live',
    view_id: 'late-view', record_turn_id: row.turn_id, seq: 7}));
  await screen.findByRole('button', { name: 'Open run Late Scan' });
  await act(async () => finish([before]));
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
});

function mountFiledViewTrace(isPending = false) {
  const subscriptions = subscriptionHub();
  const before = { ...row, iterations: [{ ...row.iterations[0], position: 0, attachments: [] }] };
  const recorded = [{ ...row.iterations[0], position: 0,
    attachments: [{ ...row.iterations[0].attachments[0], view_id: 'late-view',
      media_type: 'application/vnd.vis.live+ndjson', filename: 'Late Scan.live.ndjson' }] }];
  let finish: (value: typeof recorded) => void = () => {};
  const pending = new Promise<typeof recorded>((resolve) => { finish = resolve; });
  const liveViews = vi.fn(async () => []);
  const filedViewTrace = vi.fn(async (_sid: string, _turnId: string, _signal: AbortSignal) => isPending ? pending : recorded);
  renderSessionScreen({ client: { cachedTranscript: () => [before], liveViews, filedViewTrace }, subscriptions });
  const close = {
    type: 'view.close', kind: 'live', session_id: 's1', seq: 10,
    view_id: 'late-view', record_turn_id: row.turn_id,
  } as const;
  return { subscriptions, liveViews, filedViewTrace, close, finish: () => finish(recorded) };
}

it('reads a filed record replayed below the view snapshot cursor', async () => {
  const { subscriptions, liveViews, filedViewTrace, close } = mountFiledViewTrace();
  await act(async () => subscriptions.emit({
    type: 'subscription.ready', session_id: 's1', cursor: 9, tasks_seq: 12,
  }));
  expect(liveViews.mock.calls.length).toBeGreaterThan(1);
  await act(async () => subscriptions.emit(close));
  expect(filedViewTrace).toHaveBeenCalledOnce();
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
});

it('reads one filed record when a close is replayed during and after its first read', async () => {
  const { subscriptions, filedViewTrace, close, finish } = mountFiledViewTrace(true);
  await act(async () => {
    subscriptions.emit(close);
    subscriptions.emit(close);
  });
  expect(filedViewTrace).toHaveBeenCalledOnce();
  await act(async () => finish());
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
  await act(async () => subscriptions.emit(close));
  expect(filedViewTrace).toHaveBeenCalledOnce();
});

it('retries a replayed close after the trace and fallback fail', async () => {
  const subscriptions = subscriptionHub();
  const before = { ...row, iterations: [{ ...row.iterations[0], position: 0, attachments: [] }] };
  const recorded = [{ ...row.iterations[0], position: 0,
    attachments: [{ ...row.iterations[0].attachments[0], view_id: 'late-view',
      media_type: 'application/vnd.vis.live+ndjson', filename: 'Late Scan.live.ndjson' }] }];
  const filedViewTrace = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValueOnce(recorded);
  const openingTranscript = vi.fn().mockRejectedValueOnce(new Error('offline'));
  renderSessionScreen({ client: { cachedTranscript: () => [before], filedViewTrace, openingTranscript }, subscriptions });
  const close = { type: 'view.close', kind: 'live', session_id: 's1', seq: 10,
    view_id: 'late-view', record_turn_id: row.turn_id } as const;
  await act(async () => subscriptions.emit(close));
  expect(openingTranscript).toHaveBeenCalledOnce();
  expect(filedViewTrace).toHaveBeenCalledOnce();
  await act(async () => subscriptions.emit({type: 'subscription.ready', session_id: 's1', cursor: 9, tasks_seq: 10}));
  await act(async () => subscriptions.emit(close));
  expect(filedViewTrace).toHaveBeenCalledTimes(2);
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
});

it('reads a different record when a rewound gateway reuses a close sequence', async () => {
  const { subscriptions, filedViewTrace, close } = mountFiledViewTrace();
  await act(async () => subscriptions.emit(close));
  expect(filedViewTrace).toHaveBeenCalledOnce();
  await act(async () => {
    subscriptions.emit({type: 'event.elided', session_id: 's1', event_type: 'replay', cursor: 9, reason: 'replay_unavailable'});
    subscriptions.emit({type: 'subscription.ready', session_id: 's1', cursor: 9, tasks_seq: 10});
  });
  await act(async () => subscriptions.emit({...close, view_id: 'another-view'}));
  expect(filedViewTrace).toHaveBeenCalledTimes(2);
});

it('does not share a read between different views with the same turn and sequence', async () => {
  const { subscriptions, filedViewTrace, close, finish } = mountFiledViewTrace(true);
  await act(async () => {
    subscriptions.emit(close);
    subscriptions.emit({ ...close, view_id: 'another-view' });
  });
  expect(filedViewTrace).toHaveBeenCalledTimes(2);
  await act(async () => finish());
});

it('starts a new read for the same close key after a cursor rewind', async () => {
  const { subscriptions, filedViewTrace, close, finish } = mountFiledViewTrace(true);
  await act(async () => subscriptions.emit(close));
  const firstSignal = filedViewTrace.mock.calls[0][2];
  await act(async () => {
    subscriptions.emit({ type: 'event.elided', session_id: 's1', event_type: 'replay', cursor: 9 });
    subscriptions.emit(close);
  });
  expect(firstSignal.aborted).toBe(true);
  expect(filedViewTrace).toHaveBeenCalledTimes(2);
  await act(async () => finish());
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
  await act(async () => subscriptions.emit(close));
  expect(filedViewTrace).toHaveBeenCalledTimes(2);
});

it('recovers a failed record read on a resume after the delivered close', async () => {
  const subscriptions = subscriptionHub();
  const before = { ...row, iterations: [{ ...row.iterations[0], position: 0, attachments: [] }] };
  const recorded = [{ ...row.iterations[0], position: 0,
    attachments: [{ ...row.iterations[0].attachments[0], view_id: 'late-view',
      media_type: 'application/vnd.vis.live+ndjson', filename: 'Late Scan.live.ndjson' }] }];
  const filedViewTrace = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValue(recorded);
  const openingTranscript = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValue([before]);
  renderSessionScreen({ client: { cachedTranscript: () => [before], filedViewTrace, openingTranscript }, subscriptions });
  await act(async () => subscriptions.emit({type: 'view.close', kind: 'live', session_id: 's1', seq: 10,
    view_id: 'late-view', record_turn_id: row.turn_id}));
  expect(openingTranscript).toHaveBeenCalledOnce();
  expect(filedViewTrace).toHaveBeenCalledOnce();
  // The SSE transport has acknowledged frame 10. Normal resume is exclusive, so it will not send frame 10 again.
  await act(async () => subscriptions.emit({type: 'subscription.ready', session_id: 's1', cursor: 10, tasks_seq: 10}));
  expect(filedViewTrace).toHaveBeenCalledTimes(2);
  expect(screen.getByRole('button', { name: 'Open run Late Scan' })).toBeVisible();
});

it('does not restart the retries of a close whose reads all failed when the close is replayed', async () => {
  const subscriptions = subscriptionHub();
  const filedViewTrace = vi.fn().mockRejectedValue(new Error('offline'));
  const openingTranscript = vi.fn().mockRejectedValue(new Error('offline'));
  renderSessionScreen({ client: { cachedTranscript: () => [row], filedViewTrace, openingTranscript }, subscriptions });
  const close = {type: 'view.close', kind: 'live', session_id: 's1', seq: 10, view_id: 'late-view', record_turn_id: row.turn_id};
  await act(async () => subscriptions.emit(close));
  for (let ready = 0; ready < 6; ready++) {
    await act(async () => subscriptions.emit({type: 'subscription.ready', session_id: 's1', cursor: 10, tasks_seq: 10}));
  }
  expect(filedViewTrace).toHaveBeenCalledTimes(5);
  await act(async () => subscriptions.emit(close));
  expect(filedViewTrace).toHaveBeenCalledTimes(5);
});
