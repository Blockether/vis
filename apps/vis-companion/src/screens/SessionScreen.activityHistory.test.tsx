// @vitest-environment jsdom
// #212: removing the toolbar must not lose independently retained histories.
import type { ActivityProjection } from '../lib/activity';
import { afterEach, expect, it, vi } from 'vitest';
import { cleanup, fireEvent, screen, waitFor } from '@testing-library/react';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';
import {
  groupedActivityHistoryPage,
  GROUPED_ACTIVITY_HISTORY_IDS as ids,
} from '../dev/activity-history';

afterEach(() => {
  cleanup();
  vi.clearAllMocks();
});

it('opens the edited file in Review without expanding the inline patch', async () => {
  const path = 'src/change.ts';
  const files = [path, 'other.ts'].map((path) => ({
    path, added: 1, removed: 1, diff: `--- a/${path}\n+++ b/${path}\n@@ -1 +1 @@\n-old\n+new`,
  }));
  const activity: ActivityProjection = {
    state: 'succeeded', counts: { succeeded: 1, running: 0, failed: 0, cancelled: 0 },
    rows: [{
      id: 'edit', sequence: 1, operation: 'patch', presenter: 'generic', signal: 'mutation',
      state: 'succeeded', summary: path, fallback: { headline: 'Edited', object: path },
      resources: [{ type: 'file', id: path }],
      evidence: [{ kind: 'diff', text: path, additions: 1, deletions: 1, modifications: 1,
        is_truncated: true, is_redacted: false, lines: [{ kind: 'addition', text: 'new' }] }],
    }],
  };
  renderSessionScreen({
    session: sessionFixture({ id: 'activity-review' }),
    client: {
      sessionReview: async () => ({ revision: 'now', checkpoints: [], files }),
      cachedRunningTurn: () => ({
        turn: {
          id: 'edit-turn', request: 'Edit', answer: '', status: 'running', startedAt: Date.now(),
          iterations: [{ id: 'edit-iteration', position: 1, forms: [{ block_id: 0, source: 'edit()', activity }] }],
        }, seq: 42,
      }),
    },
  });
  fireEvent.click(await screen.findByRole('button', { name: /^Expand steps/ }));
  fireEvent.click(await screen.findByRole('button', { name: 'Expand Activity' }));
  fireEvent.click(await screen.findByRole('button', { name: `Review ${path}` }));
  expect(await screen.findByRole('tab', { name: 'Review' })).toHaveAttribute('aria-selected', 'true');
  expect(await screen.findByRole('button', { name: `Comment on ${path} line 1` })).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Comment on other.ts line 1' })).toBeNull();
  expect(screen.queryByLabelText('Unified diff')).toBeNull();
});

it.each([false, true])('loads grouped history without bulk controls (failure: %s)', async (fails) => {
  const activities = ids.map((id) => groupedActivityHistoryPage(id));
  delete activities[1].history;
  const activityPage = vi.fn(async (_sid: string, id: string, after: number) => {
    if (fails) throw new Error('Later history unavailable');
    return groupedActivityHistoryPage(id, after);
  });
  renderSessionScreen({
    client: {
      activityPage,
      cachedRunningTurn: () => ({
        turn: {
          id: 'grouped-activity-turn',
          request: 'Inspect grouped activity',
          answer: '',
          status: 'running',
          startedAt: Date.now(),
          iterations: [
            {
              id: 'grouped-iteration',
              position: 1,
              forms: activities.map((activity, block_id) => ({
                block_id,
                source: 'inspect_run()',
                activity,
              })),
            },
          ],
        },
        seq: 42,
      }),
    },
  });
  fireEvent.click(await screen.findByRole('button', { name: /^Expand steps/ }));
  const expand = await screen.findByRole('button', { name: 'Expand Activity' });
  expect(activityPage).not.toHaveBeenCalled();
  fireEvent.click(expand);
  expect(screen.queryByRole('searchbox', { name: 'Search all operations' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Copy all activity' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Export all activity' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Show more operations' })).toBeNull();
  await waitFor(() =>
    expect(activityPage).toHaveBeenCalledExactlyOnceWith(
      expect.any(String),
      ids[2],
      2,
      '',
      expect.any(AbortSignal),
    ),
  );
  if (fails) {
    expect(await screen.findByRole('alert')).toHaveTextContent('Later history unavailable');
    fireEvent.click(screen.getByRole('button', { name: /Read ×6/ }));
    expect(screen.getByText('review-1-1.rs')).toBeVisible();
    expect(screen.getByText('review-2-1.rs')).toBeVisible();
    expect(screen.getByRole('button', { name: 'Reload operations' })).toBeVisible();
  } else {
    fireEvent.click(await screen.findByRole('button', { name: /Read ×7/ }));
    expect(await screen.findByText('review-3-3.rs')).toBeVisible();
    expect(screen.getByText('review-1-1.rs')).toBeVisible();
  }
});

it('copies a partial receipt through the session gateway export', async () => {
  const activity = groupedActivityHistoryPage(ids[2]);
  const text = 'ACTIVITY\n\nRetained activity from the gateway';
  const activityExport = vi.fn().mockResolvedValue({ text: async () => text });
  const activityPage = vi.fn();
  const writeText = vi.fn().mockResolvedValue(undefined);
  vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
  try {
    renderSessionScreen({
      session: sessionFixture({ id: 'copy-session' }),
      client: {
        activityExport,
        activityPage,
        cachedRunningTurn: () => ({
          turn: {
            id: 'copy-turn', request: 'Inspect activity', answer: '', status: 'running',
            startedAt: Date.now(),
            iterations: [{
              id: 'copy-iteration', position: 1,
              forms: [{ block_id: 0, source: 'inspect_run()', activity }],
            }],
          },
          seq: 42,
        }),
      },
    });
    fireEvent.click(await screen.findByRole('button', { name: /^Expand steps/ }));
    fireEvent.click(await screen.findByRole('button', { name: 'Copy activity' }));
    await waitFor(() => expect(writeText).toHaveBeenCalledExactlyOnceWith(text));
    expect(activityExport).toHaveBeenCalledExactlyOnceWith(
      'copy-session', activity.history!.id, expect.any(AbortSignal), activity.history!.revision,
    );
    expect(activityPage).not.toHaveBeenCalled();
  } finally {
    vi.unstubAllGlobals();
  }
});
