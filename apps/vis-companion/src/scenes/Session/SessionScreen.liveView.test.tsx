// @vitest-environment jsdom
import { EDGE_EASING, EDGE_PARALLAX, EDGE_SETTLE_MS } from '@/lib/edge-back';
import { attached } from '@/lib/attach-test-fixture';
import { describe, expect, it, vi } from 'vitest';
import { act, fireEvent, screen, waitFor, within } from '@testing-library/react';

import { attachedTurn, blockUpdated, renderSessionScreen, sessionFixture, subscriptionHub, turnRow, turnStep } from './session-screen-harness';
import activityFixture from '../../../../../contract/fixtures/activity.json';
import { STORY_LIVE_VIEW } from '@/test-data/gateway-data';
import type { ActivityProjection } from '@/lib/wire.generated';
import { sseEvent } from '@/test-events';
import type { SseEvent } from '@/lib/types';

// The engine opens a view inside a tool call, so the view names that call as its owner.
const view = { ...STORY_LIVE_VIEW, owner: { invocation_id: 'call-1' } };

const connected = (on: (live: boolean) => void) => {
  on(true);
  return () => {};
};

// The picture of a run shows only after a click. Its progress meter is in the picture, not in
// the one-line controls that open it.
const expectNoPicture = () => {
  expect(screen.queryByRole('progressbar')).toBeNull();
  expect(screen.queryByRole('dialog')).toBeNull();
};

describe('live views on session open', () => {
  // Regression, user report: on a switch to a session with a running live view, the whole
  // picture showed in a frame, then folded into the step digest when the block arrived.
  it('keeps the picture behind a click while the owning block arrives', async () => {
    const liveViews = vi.fn(() => Promise.resolve([view]));
    const listeners = new Set<(event: SseEvent) => void>();
    renderSessionScreen({
      session: sessionFixture({
        status: 'running',
        live: true,
        current_turn_id: 't-live',
        running_request: 'Watch the fleet scan.',
      }),
      // The block that opened the view has not reached the trace yet.
      client: { liveViews },
      subscriptions: {
        subscribeConnection: connected,
        subscribeSession: (sid: string, on: (event: SseEvent) => void) => {
          listeners.add(on);
          on(attached(sid, { turn: attachedTurn('t-live', [turnStep('t-live')], { request: 'Watch the fleet scan.' }) }));
          return () => listeners.delete(on);
        },
      },
    });
    await screen.findByText('Watch the fleet scan.');
    await waitFor(() => expect(liveViews).toHaveBeenCalled());
    await waitFor(() => expect(listeners.size).toBeGreaterThanOrEqual(1));
    await act(async () => {});
    expect(screen.queryByText(view.title)).toBeNull();
    expectNoPicture();

    act(() => {
      for (const on of listeners) {
        on(blockUpdated('t-live', 1, { code: 'monitor()' }));
        on(blockUpdated('t-live', 2, { code: 'monitor()', activity: activityFixture as never }));
      }
    });

    const control = await screen.findByRole('button', {
      name: `Open running live view: ${view.title}`,
    });
    expectNoPicture();
    fireEvent.click(control);
    const dialog = await screen.findByRole('dialog', { name: view.title });
    expect(within(dialog).getByRole('progressbar')).toBeVisible();
    // An opened run stays open across mounts, so close it before the next test.
    fireEvent.click(within(dialog).getByRole('button', { name: `Close ${view.title}` }));
  });

  it('paints nothing for a view that outlives its running turn', async () => {
    const liveViews = vi.fn(() => Promise.resolve([view]));
    renderSessionScreen({
      client: { liveViews },
      subscriptions: { subscribeConnection: connected },
    });
    await waitFor(() => expect(liveViews).toHaveBeenCalled());
    await act(async () => {});
    expect(screen.queryByText(view.title)).toBeNull();
    expectNoPicture();
  });
});

// User report: review keys must work without opening the app list first.
const review = {
  id: 'shortcut-review', title: 'Review shortcuts', placement: 'attachment' as const, seq: 1,
  nodes: [{ id: 'review', type: 'diff' as const, patch: '--- a/a.txt\n+++ b/a.txt\n@@ -1 +1 @@\n-old\n+new', threads: [] }],
  surfaces: { inline: false, session: 'sidebar' as const },
};

const sessionReview = async () => ({ revision: 'r', files: [], checkpoints: [] });

it('warms Files before the sidebar opens and paints it without a second read', async () => {
  const suggestFiles = vi.fn(async () => [{ name: 'warm.ts', size: '', status: '', age: '' }]);
  renderSessionScreen({
    session: sessionFixture({ id: 'warm-files', root: '/work' }),
    client: { sessionReview, suggestFiles },
    subscriptions: { subscribeConnection: connected },
  });
  const toggle = await screen.findByRole('button', { name: 'Right sidebar' });
  await waitFor(() => expect(suggestFiles).toHaveBeenCalledTimes(1));
  fireEvent.click(toggle);
  expect(screen.getByText('warm.ts')).toBeVisible();
  await act(() => new Promise<void>((resolve) => setTimeout(resolve, 10)));
  expect(suggestFiles).toHaveBeenCalledTimes(1);
});

it('slides the phone sidebar over the transcript like a chat opening over the list', async () => {
  renderSessionScreen({
    session: sessionFixture({ id: 'sidebar-slide' }),
    client: { sessionReview, suggestFiles: async () => [] },
    subscriptions: { subscribeConnection: connected },
  });
  const toggle = await screen.findByRole('button', { name: 'Right sidebar' });
  const original = HTMLElement.prototype.animate;
  const animate = vi.fn(() => ({ cancel: vi.fn() } as unknown as Animation));
  HTMLElement.prototype.animate = animate;
  try {
    fireEvent.click(toggle);
    const timing = { duration: EDGE_SETTLE_MS, easing: EDGE_EASING };
    expect(animate).toHaveBeenCalledWith([{ transform: 'translateX(100%)' }, { transform: 'none' }], timing);
    expect(animate).toHaveBeenCalledWith([{ transform: 'none' }, { transform: `translateX(-${EDGE_PARALLAX * 100}%)` }], timing);
  } finally {
    HTMLElement.prototype.animate = original;
  }
});

it('keeps the phone sidebar open after the click that follows a tap', async () => {
  renderSessionScreen({
    session: sessionFixture({ id: 'phone-sidebar' }),
    client: { sessionReview, suggestFiles: async () => [] },
    subscriptions: { subscribeConnection: connected },
  });
  const toggle = await screen.findByRole('button', { name: 'Right sidebar' });
  const close = { name: 'Close right sidebar' };
  const touch = { pointerType: 'touch', button: 0, clientX: 0, clientY: 0 };
  fireEvent.pointerDown(toggle, touch);
  fireEvent.pointerUp(toggle, touch);
  // The phone sheet puts its close button under the same fingertip.
  fireEvent.click(screen.queryByRole('button', close) ?? toggle);
  expect(toggle).toHaveAttribute('aria-expanded', 'true');
  expect(screen.getByRole('button', close).parentElement).toHaveClass('icon-row');
  fireEvent.click(screen.getByRole('button', close));
  expect(toggle).toHaveAttribute('aria-expanded', 'false');
});

it('restores the sidebar tab and file tree only in their session', async () => {
  const visit = (id: string) => renderSessionScreen({
    session: sessionFixture({ id }),
    client: { sessionReview, suggestFiles: async () => [{ name: 'src/', size: '', age: '', status: '' }] },
    subscriptions: { subscribeConnection: connected },
  });
  const first = visit('sidebar-a');
  fireEvent.click(await screen.findByRole('button', { name: 'Right sidebar' }));
  fireEvent.click(await screen.findByText('src'));
  fireEvent.click(screen.getByRole('tab', { name: 'Review' }));
  first.unmount();
  const other = visit('sidebar-b');
  expect(await screen.findByRole('button', { name: 'Right sidebar' })).toHaveAttribute('aria-expanded', 'false');
  other.unmount();
  visit('sidebar-a');
  expect(await screen.findByRole('tab', { name: 'Review' })).toHaveAttribute('aria-selected', 'true');
  fireEvent.click(screen.getByRole('tab', { name: 'Files' }));
  expect(await screen.findByTitle('src/')).toHaveAttribute('aria-expanded', 'true');
});

it('toggles native review without a live app and switches to Files', async () => {
  const read = vi.fn(sessionReview);
  renderSessionScreen({
    client: { sessionReview: read, suggestFiles: async () => [] },
    subscriptions: { subscribeConnection: connected },
  });
  const toggle = await screen.findByRole('button', { name: 'Right sidebar' });
  fireEvent.click(toggle);
  const files = await screen.findByRole('tab', { name: 'Files' });
  expect(files.querySelector('svg.lucide-folder-open')).toHaveAttribute('aria-hidden', 'true');
  for (const name of ['Files', 'Review']) {
    expect(screen.getByRole('tab', { name })).toHaveClass('picker-height');
  }
  expect(screen.getByRole('tab', { name: 'Review' }).querySelector('svg.lucide-git-pull-request')).toBeInTheDocument();
  expect(files).toHaveAttribute('aria-selected', 'true');
  expect(files.closest('header')).toHaveClass('after:border-b');
  expect(read).not.toHaveBeenCalled();
  fireEvent.keyDown(document.body, { key: 'd', ctrlKey: true });
  const tab = await screen.findByRole('tab', { name: 'Review' });
  expect(tab).toHaveAttribute('aria-selected', 'true');
  expect(tab.closest('header')).toHaveClass('after:border-b');
  expect(await screen.findByText(/No net changes/)).toBeVisible();
  expect(read).toHaveBeenCalledOnce();
  const bar = tab.closest('header')!;
  expect(bar).toBeInTheDocument();
  expect(tab).toHaveClass('bg-accent', 'text-accent-foreground');
  expect(tab).not.toHaveClass('border-b');
  for (const item of [files, tab]) expect(item).toHaveClass('pl-(--layout-compact)', 'pr-(--layout-xs)', 'gap-(--layout-xs)', 'rhythm-tab');
  expect(within(bar).queryByRole('button', { name: 'Refresh' })).toBeNull();
  const review = screen.getByRole('region', { name: 'Review changes' });
  const refresh = within(review).getByRole('button', { name: 'Refresh' });
  expect(refresh.closest('[aria-label="Diff display"]')).toBeVisible();
  fireEvent.click(refresh);
  await waitFor(() => expect(read).toHaveBeenCalledTimes(2));
  expect(within(bar).queryByRole('button', { name: 'More actions' })).toBeNull();
  fireEvent.keyDown(tab, { key: 'ArrowLeft' });
  expect(files).toHaveAttribute('aria-selected', 'true');
  fireEvent.click(tab);
  fireEvent.keyDown(document.body, { key: 'd', metaKey: true });
  expect(toggle).toHaveAttribute('aria-expanded', 'false');
  expect(tab).not.toBeInTheDocument();
});

it('refreshes only the visible Review once per turn, including a queued handoff', async () => {
  const hub = subscriptionHub();
  const read = vi.fn(sessionReview);
  const rows: ReturnType<typeof turnRow>[] = [];
  renderSessionScreen({
    session: sessionFixture({ id: 'review-on-settle' }),
    client: { sessionReview: read, suggestFiles: async () => [], transcript: async () => [...rows] },
    subscriptions: { ...hub, subscribeConnection: connected },
  });
  let seq = 0;
  const emit = (type: 'turn.started' | 'turn.completed', turn_id: string) => hub.emit(sseEvent(type, { turn_id, seq: ++seq }));
  const finish = (id: string, next?: string) => act(async () => {
    rows.push(turnRow({ turn_id: id }));
    emit('turn.completed', id);
    if (next) emit('turn.started', next);
    // A detail frame flushes the session batch immediately.
    hub.emit(sseEvent('session.detail', { seq: ++seq }));
  });
  const toggle = await screen.findByRole('button', { name: 'Right sidebar' });
  await finish('hidden', 'first');
  fireEvent.click(toggle);
  expect(read).not.toHaveBeenCalled();
  fireEvent.click(await screen.findByRole('tab', { name: 'Review' }));
  await screen.findByText(/No net changes/);
  const panel = screen.getByRole('region', { name: 'Review changes' });
  fireEvent.keyDown(panel, { key: '2' });
  await screen.findByRole('button', { name: 'Unstaged' });
  expect(read).toHaveBeenCalledTimes(2);
  await act(async () => {
    hub.emit(sseEvent('step.updated', { turn_id: 'first', seq: ++seq, step: turnStep('first') }));
    hub.emit(sseEvent('session.detail', { seq: ++seq }));
  });
  expect(read).toHaveBeenCalledTimes(2);
  await finish('first', 'second');
  expect(read).toHaveBeenCalledTimes(3);
  expect(read).toHaveBeenLastCalledWith('review-on-settle', { action: 'read', scope: 'unstaged' }, expect.any(AbortSignal));
  await act(async () => {
    emit('turn.completed', 'first');
    hub.emit(sseEvent('session.detail', { seq: ++seq }));
  });
  expect(read).toHaveBeenCalledTimes(3);
  fireEvent.click(screen.getByRole('tab', { name: 'Files' }));
  await finish('second', 'third');
  expect(read).toHaveBeenCalledTimes(3);
  fireEvent.click(screen.getByRole('tab', { name: 'Review' }));
  await screen.findByRole('button', { name: 'Unstaged' });
  expect(read).toHaveBeenCalledTimes(4);
  fireEvent.click(screen.getByRole('button', { name: 'Close right sidebar' }));
  await finish('third');
  expect(read).toHaveBeenCalledTimes(4);
});

// User report: the session menu lists each app by its name, with no dialog between.
it('opens a session app from the session menu', async () => {
  renderSessionScreen({
    client: { liveViews: async () => [review], liveView: async () => review },
    subscriptions: { subscribeConnection: connected },
  });
  fireEvent.click(await screen.findByRole('button', { name: /^Session actions/ }));
  const app = await screen.findByRole('button', { name: /^Review shortcuts/ });
  expect(screen.queryByRole('button', { name: /^Open artifacts/ })).toBeNull();
  fireEvent.click(app);
  expect(await screen.findByRole('radio', { name: 'Split' })).toBeInTheDocument();
});

// User rule: a disconnected app never opens from the session menu or its key.
it('does not open a disconnected session app', async () => {
  const lost = { ...review, id: 'lost-review', is_disconnected: true };
  const liveView = vi.fn(async (..._args: unknown[]) => lost);
  const liveViews = vi.fn(async () => [lost]);
  renderSessionScreen({
    session: sessionFixture({ id: 'disconnected-app' }),
    client: { liveViews, liveView, sessionReview },
    subscriptions: { subscribeConnection: connected },
  });
  await waitFor(() => expect(liveViews).toHaveBeenCalled());
  await act(async () => {});
  fireEvent.keyDown(document.body, { key: 'd', ctrlKey: true });
  fireEvent.click(await screen.findByRole('button', { name: /^Session actions/ }));
  const item = await screen.findByRole('button', { name: /^Review shortcuts/ });
  expect(item).toBeDisabled();
  expect(within(item).getByText('Disconnected')).toBeInTheDocument();
  fireEvent.click(item);
  await act(async () => {});
  expect(screen.queryByRole('button', { name: 'Comment on a.txt line 1' })).toBeNull();
  expect(screen.getByRole('region', { name: 'Review changes' })).toBeInTheDocument();
  // An earlier test can leave another app to restore; only the disconnected app counts.
  expect(liveView.mock.calls.some((call) => (call as unknown[])[1] === 'lost-review')).toBe(false);
});

// User rule: a session that comes back does not open its app again when the app is now disconnected.
it('closes a restored session app when the first list read says it is disconnected', async () => {
  const kept = { ...review, id: 'restored-review' };
  const shown = renderSessionScreen({
    client: { liveViews: async () => [kept], liveView: async () => kept },
    subscriptions: { subscribeConnection: connected },
  });
  fireEvent.click(await screen.findByRole('button', { name: /^Session actions/ }));
  fireEvent.click(await screen.findByRole('button', { name: /^Review shortcuts/ }));
  expect(await screen.findByRole('radio', { name: 'Split' })).toBeInTheDocument();
  shown.unmount();
  const lost = { ...kept, is_disconnected: true };
  const liveViews = vi.fn(async () => [lost]);
  renderSessionScreen({
    client: { liveViews, liveView: async () => lost },
    subscriptions: { subscribeConnection: connected },
  });
  await waitFor(() => expect(liveViews).toHaveBeenCalled());
  await waitFor(() => expect(screen.queryByRole('radio', { name: 'Split' })).toBeNull());
});

it('opens the selected file in Review without expanding the inline patch', async () => {
  const path = 'src/change.ts';
  const sessionReview = vi.fn(async () => ({
    revision: 'r', checkpoints: [], files: [
      { path, diff: '@@ -1 +1 @@\n-old\n+new', added: 1, removed: 1 },
      { path: 'other.ts', diff: '@@ -2 +2 @@\n-x\n+y', added: 1, removed: 1 },
    ],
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
      sessionReview,
      cachedRunningTurn: () => ({
        turn: {
          id: 'edit-turn', request: 'Edit', status: 'running', startedAt: Date.now(),
        }, seq: 42,
      }),
    },
    attachSteps: [turnStep('edit-turn', 1, { blocks: [{ code: 'edit()', activity }] })],
  });
  fireEvent.click(await screen.findByRole('button', { name: /^Expand steps/ }));
  fireEvent.click(await screen.findByRole('button', { name: `Review ${path}` }));
  expect(await screen.findByRole('tab', { name: 'Review' })).toHaveAttribute('aria-selected', 'true');
  expect(await screen.findByRole('region', { name: path })).toBeVisible();
  expect(screen.queryByRole('region', { name: 'other.ts' })).toBeNull();
  expect(sessionReview).toHaveBeenCalledOnce();
  expect(screen.queryByLabelText('Unified diff')).toBeNull();
});

it('appends a native review note to the draft without submitting a turn', async () => {
  const submitTurn = vi.fn();
  const read = vi.fn(async () => ({
    revision: 'r', checkpoints: [], files: [
      { path: 'src/a.ts', added: 1, removed: 1, diff: 'diff --git a/src/a.ts b/src/a.ts\n@@ -3 +8 @@\n-old\n+new' },
    ],
  }));
  renderSessionScreen({
    session: sessionFixture({ id: 'native-review-note' }),
    client: { sessionReview: read, submitTurn },
    subscriptions: { subscribeConnection: connected },
  });
  const composer = await screen.findByRole('textbox', { name: 'Message Vis' });
  fireEvent.change(composer, { target: { value: 'Existing draft' } });
  fireEvent.keyDown(document.body, { key: 'd', ctrlKey: true });
  fireEvent.click(await screen.findByRole('button', { name: 'Comment on src/a.ts old line 3' }));
  // A click can come before the row listens to its state. The control then shows a moment later.
  fireEvent.click(await screen.findByRole('button', { name: 'Add comment' }));
  const editor = screen.getByRole('textbox', { name: 'Comment on src/a.ts line 3' });
  fireEvent.keyDown(editor, { key: 'r' });
  fireEvent.change(editor, { target: { value: 'Restore this line' } });
  fireEvent.click(screen.getByRole('button', { name: 'Comment' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Add to prompt' }));
  expect(composer).toHaveTextContent(/Existing draft.*src\/a.ts.*old line 3.*Restore this line/);
  expect(read).toHaveBeenCalledOnce();
  expect(submitTurn).not.toHaveBeenCalled();
});

it('opens a file in the lower tab strip on a narrow screen', async () => {
  renderSessionScreen({
    session: sessionFixture({ id: 'narrow-files', root: '/work' }),
    client: {
      sessionReview,
      suggestFiles: async () => [{ name: 'Cargo.lock', size: '', status: '', age: '' }],
      readPath: async (_sid: string, path: string) => ({
        kind: 'text', path, line: 1, first_line: 1, lines: ['# Generated by Cargo', 'version = 4'],
        is_truncated: false, size_bytes: 32,
      }),
    },
    subscriptions: { subscribeConnection: connected },
  });
  fireEvent.click(await screen.findByRole('button', { name: 'Right sidebar' }));
  fireEvent.click(await screen.findByText('Cargo.lock'));
  const strip = screen.getByRole('tablist', { name: 'Open files' });
  expect(within(strip).getByRole('tab', { name: 'Cargo.lock' })).toHaveAttribute('aria-selected', 'true');
  expect(await screen.findByText('# Generated by Cargo')).toBeVisible();
  fireEvent.click(within(strip).getByRole('button', { name: 'Close Cargo.lock' }));
  expect(screen.queryByRole('tablist', { name: 'Open files' })).toBeNull();
  expect(screen.getByRole('tab', { name: 'Files' })).toBeVisible();
});
