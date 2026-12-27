// @vitest-environment jsdom
// Issue #421: an app attachment opens one surface that reads the host state,
// follows the session stream and saves through the view actions.
import { attached } from '../lib/attach-test-fixture';
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { useCallback, useState } from 'react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import type { GatewayClient } from '../lib/gateway';
import { appSummary, liveViewFromWire, type LiveView } from '../lib/live-view';
import { SessionEventsContext } from '../lib/session-events';
import type { SessionSubscriptionHub } from '../lib/subscriptions';
import type { IterationAttachment, ViewOperatorAction } from '../lib/wire.generated';
import type { SseEvent } from '../lib/types';
import { VIEW_PATCH_EVENT } from '../lib/view';
import { AppAttachmentRow, AppSurface, AppsListDialog } from './AppAttachment';
import { AppRevealContext, SessionAppViewsContext } from './app-view';
import { useLiveViews, useSessionAppList, useSessionViews } from '../lib/session-views';
import { StoryAppHost, TODO, type StoryApp } from '../dev/story-apps';
import { VIEW_CLOSE_EVENT, VIEW_OPEN_EVENT } from '../lib/view';

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
});

function wire(seq: number, draft?: string) {
  return {
    id: 'app-1',
    title: 'Code review',
    placement: 'attachment',
    seq,
    nodes: [
      {
        id: 'review',
        type: 'diff',
        patch: '--- a/src/a.ts\n+++ b/src/a.ts\n@@ -1 +1 @@\n-const a = 1;\n+const a = 2; // a long line that scrolls sideways on a phone',
        new_revision: 'bbb',
        threads: [
          {
            id: 't1',
            anchor: { path: 'src/a.ts', side: 'new', line: 1 },
            messages: [{ id: 'm1', author: { kind: 'agent', name: 'Vis' }, body: 'Bumped it.', created_at: 1 }],
            ...(draft ? { draft } : {}),
          },
        ],
      },
    ],
  };
}

function view(seq: number, draft?: string): LiveView {
  const parsed = liveViewFromWire(wire(seq, draft));
  if (!parsed) throw new Error('fixture must parse');
  return parsed;
}

function fakeHub() {
  const listeners = new Set<(event: SseEvent) => void>();
  const connection = new Set<(connected: boolean) => void>();
  const hub = {
    subscribeSession: (_sid: string, listener: (event: SseEvent) => void) => {
      listeners.add(listener);
      listener(attached(_sid));
      return () => listeners.delete(listener);
    },
    subscribeConnection: (listener: (connected: boolean) => void) => {
      connection.add(listener);
      listener(true);
      return () => connection.delete(listener);
    },
  } as unknown as SessionSubscriptionHub;
  return {
    hub,
    emit: (event: SseEvent) => listeners.forEach((listener) => listener(event)),
    connect: (connected: boolean) => connection.forEach((listener) => listener(connected)),
  };
}

function fakeClient(reads: LiveView[], act: (action: ViewOperatorAction) => Promise<unknown>) {
  const liveView = vi.fn(async () => reads.shift() ?? null);
  const viewAction = vi.fn(async (_sid: string, _vid: string, action: ViewOperatorAction) => act(action));
  return {
    client: { liveView, viewAction, liveViewLog: vi.fn() } as unknown as GatewayClient,
    liveView,
    viewAction,
  };
}

function open(client: GatewayClient, hub: SessionSubscriptionHub | null) {
  return render(
    <SessionEventsContext.Provider value={hub}>
      <div data-session-surface>
        <AppSurface client={client} sid="s1" viewId="app-1" fallbackTitle="code-review" onClose={() => undefined} />
      </div>
    </SessionEventsContext.Provider>,
  );
}

describe('AppSurface', () => {
  it('reads the app, folds its patches and reads again after a seq gap', async () => {
    const { hub, emit } = fakeHub();
    const { client, liveView } = fakeClient([view(3), view(9, 'From the other client')], async () => ({}));
    open(client, hub);
    expect(await screen.findByText('Bumped it.')).toBeInTheDocument();
    // A live app is the usual case: its header shows no state word.
    expect(screen.queryByText('Live')).toBeNull();
    act(() =>
      emit({
        type: VIEW_PATCH_EVENT,
        kind: 'live',
        view_id: 'app-1',
        first_seq: 4,
        patch: {
          seq: 4,
          ops: [
            {
              op: 'thread',
              node_id: 'review',
              thread: {
                id: 't1',
                anchor: { path: 'src/a.ts', side: 'new', line: 1 },
                messages: [{ id: 'm1', author: { kind: 'agent', name: 'Vis' }, body: 'Bumped it.', created_at: 1 }],
                draft: 'Patched draft',
              },
            },
          ],
        },
      }),
    );
    expect(screen.getByText('Patched draft')).toBeInTheDocument();
    act(() =>
      emit({ type: VIEW_PATCH_EVENT, kind: 'live', view_id: 'app-1', first_seq: 8, patch: { seq: 8, ops: [] } }),
    );
    expect(await screen.findByText('From the other client')).toBeInTheDocument();
    expect(liveView).toHaveBeenCalledTimes(2);
  });

  // Report: each step sent the whole patch of a review to a phone that did not show
  // the review. The gateway now leaves out a large app patch, and the opened app reads.
  it('reads the app again after a frame whose large patch the gateway left out', async () => {
    const { hub, emit } = fakeHub();
    const { client, liveView } = fakeClient([view(3), view(4, 'After the large patch')], async () => ({}));
    open(client, hub);
    expect(await screen.findByText('Bumped it.')).toBeInTheDocument();
    act(() =>
      emit({ type: VIEW_PATCH_EVENT, kind: 'live', view_id: 'app-1', first_seq: 4, is_elided: true, last_seq: 4 }),
    );
    expect(await screen.findByText('After the large patch')).toBeInTheDocument();
    expect(liveView).toHaveBeenCalledTimes(2);
    // The first read takes the whole view. The second asks for the frames after seq 3.
    const held = liveView.mock.calls.map((call) => (call as unknown[])[3] ?? null);
    expect(held).toEqual([null, expect.objectContaining({ seq: 3 })]);
  });

  it('saves a draft with base_seq and the revision, then reads again on a conflict', async () => {
    const { hub } = fakeHub();
    const { client, viewAction, liveView } = fakeClient([view(3, 'Mine'), view(5, 'Theirs')], async () => {
      return { is_accepted: false, reason: 'conflict', seq: 5 };
    });
    open(client, hub);
    fireEvent.click(await screen.findByRole('button', { name: 'Edit note' }));
    fireEvent.change(screen.getByRole('textbox', { name: 'Note' }), { target: { value: 'Mine, edited' } });
    fireEvent.click(screen.getByRole('button', { name: 'Save' }));
    expect(await screen.findByText('Changed elsewhere')).toBeInTheDocument();
    expect(viewAction.mock.calls[0][2]).toEqual({
      action: 'draft',
      node_id: 'review',
      thread_id: 't1',
      body: 'Mine, edited',
      base_seq: 3,
      revision: 'bbb',
    });
    await waitFor(() => expect(liveView).toHaveBeenCalledTimes(2));
  });

  it('keeps a canvas edit and retries only after showing the competing draft', async () => {
    const canvas = (seq: number, draft: string) => {
      const parsed = liveViewFromWire({ ...wire(seq), nodes: [{
        id: 'board', type: 'canvas', cards: [{ id: 'plan', title: 'Plan' }],
        threads: [{ id: 'note', item_id: 'plan', messages: [], draft }],
      }] });
      if (!parsed) throw new Error('Expected a canvas app');
      return parsed;
    };
    const { hub, emit } = fakeHub();
    const { client, viewAction, liveView } = fakeClient([canvas(3, 'Saved A'), canvas(5, 'Saved C')], async (action) => {
      if ('base_seq' in action && action.base_seq === 5) return { is_accepted: true, seq: 6 };
      return { is_accepted: false, reason: 'conflict', seq: 5 };
    });
    open(client, hub);
    fireEvent.click(await screen.findByRole('button', { name: /1 comment on Plan/ }));
    fireEvent.click(screen.getByRole('button', { name: 'Edit' }));
    const field = screen.getByRole('textbox', { name: 'Edit comment' });
    fireEvent.change(field, { target: { value: 'Local B' } });
    act(() => emit({
      type: VIEW_PATCH_EVENT, kind: 'live', view_id: 'app-1', first_seq: 4,
      patch: { seq: 4, ops: [{ op: 'thread', node_id: 'board', thread: { id: 'note', item_id: 'plan', messages: [], draft: 'Saved B' } }] },
    }));
    fireEvent.click(screen.getByRole('button', { name: 'Save' }));
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(1));
    expect(viewAction).toHaveBeenCalledExactlyOnceWith('s1', 'app-1', {
      action: 'draft', node_id: 'board', thread_id: 'note', body: 'Local B', base_seq: 3,
    });
    expect(await screen.findByText('Saved C')).toBeInTheDocument();
    expect(field).toHaveValue('Local B');
    expect(liveView).toHaveBeenCalledTimes(2);
    fireEvent.click(screen.getByRole('button', { name: 'Retry save' }));
    await waitFor(() => expect(viewAction).toHaveBeenLastCalledWith('s1', 'app-1', {
      action: 'draft', node_id: 'board', thread_id: 'note', body: 'Local B', base_seq: 5,
    }));
    await waitFor(() => expect(field).not.toBeInTheDocument());
  });

  it('reads the app again after a reconnect', async () => {
    const { hub, connect, emit } = fakeHub();
    const { client, liveView } = fakeClient([view(3), view(4)], async () => ({}));
    open(client, hub);
    await screen.findByText('Bumped it.');
    act(() => connect(false));
    act(() => { connect(true); emit(attached('s1')); });
    await waitFor(() => expect(liveView).toHaveBeenCalledTimes(2));
  });

  it('shows a disconnected or closed app read only', async () => {
    const disconnected = liveViewFromWire({ ...wire(3, 'Kept'), is_stale: true });
    const { client } = fakeClient(disconnected ? [disconnected] : [], async () => ({}));
    open(client, null);
    expect(await screen.findByRole('img', { name: 'Disconnected' })).toBeInTheDocument();
    expect(screen.queryByRole('button', { name: 'Edit note' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Remove' })).toBeNull();
  });

  it('names a closed app once and never as Done', async () => {
    // Issue #430: a closed app read "Closed" in the title and "Done" over the body,
    // and "Done" looked like a successful Save that the app never reported.
    const closed = liveViewFromWire({ ...wire(3), is_closed: true });
    const { client } = fakeClient(closed ? [closed] : [], async () => ({}));
    open(client, null);
    expect(await screen.findAllByRole('img', { name: 'Closed' })).toHaveLength(1);
    expect(screen.queryByText('Done')).toBeNull();
  });
});

// Live apps: an app is any app, so its buttons, cards, tables and keys reach the owner.
function game(seq: number, extra: Record<string, unknown> = {}) {
  const parsed = liveViewFromWire({
    id: 'app-1',
    title: 'Counter',
    placement: 'attachment',
    seq,
    nodes: [
      { id: 'count', type: 'status', label: 'Count', text: String(seq) },
      { id: 'inc', type: 'button', label: 'Add one' },
      { id: 'pick', type: 'card', title: 'Pick me', is_selectable: true },
      { id: 'name', type: 'plaintext', label: 'Name' },
      {
        id: 'rows',
        type: 'table',
        columns: [{ id: 'name', label: 'Name' }],
        rows: [{ id: 'r1', cells: ['One'] }],
        is_selectable: true,
      },
    ],
    shortcuts: [
      { key: 'ArrowUp', action: 'up', label: 'Up' },
      { key: '+', node_id: 'inc' },
      { key: 'q', action: 'quit' },
    ],
    ...extra,
  });
  if (!parsed) throw new Error('fixture must parse');
  return parsed;
}

function nodeButton(id: string): HTMLButtonElement {
  const found = document.querySelector<HTMLButtonElement>(`[data-node-id="${id}"]`);
  if (!found) throw new Error(`no node ${id}`);
  return found;
}

function accepted(action: ViewOperatorAction) {
  return Promise.resolve({ action: action.action, view_id: 'app-1', is_accepted: true, seq: 9 });
}

describe('AppSurface controls and keys', () => {
  it('sends a button press and a card press as activate', async () => {
    const { client, viewAction } = fakeClient([game(3)], accepted);
    open(client, null);
    await screen.findByText('Pick me');
    fireEvent.click(nodeButton('inc'));
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(1));
    expect(viewAction.mock.calls[0][2]).toEqual({ action: 'activate', node_id: 'inc' });
    fireEvent.click(nodeButton('pick'));
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(2));
    expect(viewAction.mock.calls[1][2]).toEqual({ action: 'activate', node_id: 'pick' });
  });

  // User report 2026-11-08: a Live apps gallery card opened its app, but the screen
  // stayed on the gallery. Only a press that the owner took shows the app.
  it('asks to show the app that an accepted card press reveals, by click or by key', async () => {
    const gallery = liveViewFromWire({
      id: 'app-1',
      title: 'Live apps',
      placement: 'attachment',
      extension: 'demo-apps',
      seq: 1,
      nodes: [{ id: 'open-todo', type: 'card', title: 'Todo', is_selectable: true, reveals: 'todo' }],
      shortcuts: [{ key: '2', node_id: 'open-todo' }],
    })!;
    let refuse = false;
    const { client, viewAction } = fakeClient([gallery], async (action) => {
      if (refuse) return { is_accepted: false, reason: 'disconnected' };
      return accepted(action);
    });
    const reveal = vi.fn();
    render(
      <AppRevealContext.Provider value={reveal}>
        <div data-session-surface>
          <AppSurface client={client} sid="s1" viewId="app-1" fallbackTitle="Live apps" onClose={() => undefined} />
        </div>
      </AppRevealContext.Provider>,
    );
    await screen.findByText('Todo');
    fireEvent.click(nodeButton('open-todo'));
    await waitFor(() => expect(reveal).toHaveBeenCalledWith({ extension: 'demo-apps', key: 'todo' }));
    fireEvent.keyDown(document.body, { key: '2' });
    await waitFor(() => expect(reveal).toHaveBeenCalledTimes(2));
    refuse = true;
    fireEvent.click(nodeButton('open-todo'));
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(3));
    expect(reveal).toHaveBeenCalledTimes(2);
  });

  it('sends an owner key as a shortcut action, in the order pressed', async () => {
    const order: string[] = [];
    let release: () => void = () => undefined;
    const gate = new Promise<void>((resolve) => {
      release = resolve;
    });
    const { client, viewAction } = fakeClient([game(3)], async (action) => {
      if (action.action === 'shortcut') order.push(action.key);
      if (order.length === 1) await gate;
      return accepted(action);
    });
    open(client, null);
    await screen.findByRole('toolbar', { name: 'App keys' });
    fireEvent.keyDown(document.body, { key: 'ArrowUp' });
    fireEvent.keyDown(document.body, { key: 'q' });
    // The second key waits for the first answer.
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(1));
    release();
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(2));
    expect(order).toEqual(['ArrowUp', 'q']);
    expect(viewAction.mock.calls[0][2]).toEqual({ action: 'shortcut', key: 'ArrowUp' });
    fireEvent.keyDown(window, { key: 'ArrowUp' });
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(3));
  });

  it('presses the bound node for a node key', async () => {
    const { client, viewAction } = fakeClient([game(3)], accepted);
    open(client, null);
    await screen.findByText('Pick me');
    fireEvent.keyDown(document.body, { key: '+' });
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(1));
    expect(viewAction.mock.calls[0][2]).toEqual({ action: 'activate', node_id: 'inc' });
    expect(nodeButton('inc').getAttribute('aria-keyshortcuts')).toBe('+');
  });

  it('leaves keys with a modifier, a held key and a key in a field alone', async () => {
    const { client, viewAction } = fakeClient([game(3)], accepted);
    open(client, null);
    const name = await screen.findByRole('textbox', { name: 'Name' });
    fireEvent.keyDown(document.body, { key: 'q', ctrlKey: true });
    fireEvent.keyDown(document.body, { key: 'q', metaKey: true });
    fireEvent.keyDown(document.body, { key: 'q', repeat: true });
    fireEvent.keyDown(name, { key: 'q' });
    fireEvent.keyDown(document.body, { key: 'Escape' });
    await new Promise((resolve) => setTimeout(resolve, 20));
    expect(viewAction).not.toHaveBeenCalled();
  });

  it('follows a shortcuts patch and takes no keys when the app closes', async () => {
    const { hub, emit } = fakeHub();
    const { client, viewAction } = fakeClient([game(3), game(5, { is_closed: true })], accepted);
    open(client, hub);
    await screen.findByRole('toolbar', { name: 'App keys' });
    act(() =>
      emit({
        type: VIEW_PATCH_EVENT,
        kind: 'live',
        view_id: 'app-1',
        first_seq: 4,
        patch: { seq: 4, ops: [{ op: 'shortcuts', shortcuts: [{ key: 'r', action: 'restart', label: 'Restart' }] }] },
      }),
    );
    expect(screen.getByRole('toolbar', { name: 'App keys' }).textContent).toContain('Restart');
    fireEvent.keyDown(document.body, { key: 'q' });
    act(() => emit({ type: VIEW_CLOSE_EVENT, kind: 'live', view_id: 'app-1' }));
    await waitFor(() => expect(screen.queryByRole('toolbar', { name: 'App keys' })).toBeNull());
    fireEvent.keyDown(document.body, { key: 'r' });
    await new Promise((resolve) => setTimeout(resolve, 20));
    expect(viewAction).not.toHaveBeenCalled();
  });

  it('sends a table selection as select', async () => {
    const { client, viewAction } = fakeClient([game(3)], accepted);
    open(client, null);
    fireEvent.click(await screen.findByRole('button', { name: 'Select One' }));
    await waitFor(() => expect(viewAction).toHaveBeenCalled());
    expect(viewAction.mock.calls[0][2]).toEqual({ action: 'select', node_id: 'rows', item_ids: ['r1'] });
  });
});

function AppNames({ client, hub }: { client: GatewayClient; hub: SessionSubscriptionHub }) {
  const apps = useLiveViews(client, hub, 's1').filter((view) => view.placement === 'attachment');
  return <p data-testid="apps">{apps.map((one) => `${one.title}:${one.is_closed ? 'closed' : 'open'}`).join(',')}</p>;
}

describe('session app list', () => {
  it('adds an opened app, follows a close and reads the list again after a reconnect', async () => {
    const { hub, emit } = fakeHub();
    const liveViews = vi.fn(async () => [game(3)]);
    const client = { liveViews } as unknown as GatewayClient;
    render(<AppNames client={client} hub={hub} />);
    await waitFor(() => expect(screen.getByTestId('apps').textContent).toBe('Counter:open'));
    act(() =>
      emit({
        type: VIEW_OPEN_EVENT,
        kind: 'live',
        view_id: 'app-2',
        view: { id: 'app-2', title: 'Board', placement: 'attachment', seq: 1, nodes: [{ id: 'p', type: 'paragraph', text: 'x' }] },
      }),
    );
    // A view that is not an app stays out of the list.
    act(() =>
      emit({
        type: VIEW_OPEN_EVENT,
        kind: 'live',
        view_id: 'run-1',
        view: { id: 'run-1', title: 'Run', seq: 1, nodes: [{ id: 'p', type: 'paragraph', text: 'x' }] },
      }),
    );
    expect(screen.getByTestId('apps').textContent).toBe('Counter:open,Board:open');
    act(() => emit({ type: VIEW_CLOSE_EVENT, kind: 'live', view_id: 'app-2' }));
    expect(screen.getByTestId('apps').textContent).toBe('Counter:open,Board:closed');
    expect(liveViews).toHaveBeenCalledTimes(2);
    act(() => emit(attached('s1', { reset: false })));
    expect(liveViews).toHaveBeenCalledTimes(2);
    act(() => emit(attached('s1')));
    await waitFor(() => expect(liveViews).toHaveBeenCalledTimes(3));
  });
});

function wizard(seq: number, extra: Record<string, unknown> = {}): LiveView {
  const parsed = liveViewFromWire({
    id: 'app-1',
    title: 'Deploy wizard',
    placement: 'attachment',
    seq,
    nodes: [
      { id: 'agree', type: 'checkbox', label: 'I read the notes' },
      {
        id: 'env',
        type: 'select',
        label: 'Environment',
        options: [
          { value: 'staging', label: 'Staging' },
          { value: 'prod', label: 'Production' },
        ],
      },
      { id: 'next', type: 'button', label: 'Next' },
    ],
    shortcuts: [
      { key: 'n', node_id: 'next' },
      { key: 'ArrowUp', action: 'up', label: 'Up' },
      { key: 'k', action: 'up', label: 'Up' },
    ],
    ...extra,
  });
  if (!parsed) throw new Error('fixture must parse');
  return parsed;
}

describe('AppAttachmentRow in the transcript', () => {
  // User report 2026-11-02: an app opened from its transcript row covered the session in a
  // dialog; it must open where its row was. Keys go to it only while the focus is inside it.
  it('opens the app in place of its row, takes keys only from inside and gives the row back', async () => {
    const { client, viewAction } = fakeClient([game(3)], accepted);
    const attachment = { view_id: 'app-1', filename: 'counter.app.json' } as unknown as IterationAttachment;
    render(
      <SessionEventsContext.Provider value={null}>
        <div data-session-surface>
          <AppAttachmentRow client={client} sid="s1" attachment={attachment} />
        </div>
      </SessionEventsContext.Provider>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Open app counter' }));
    await screen.findByRole('toolbar', { name: 'App keys' });
    expect(screen.queryByRole('dialog')).toBeNull();
    expect(screen.queryByRole('button', { name: 'Open app counter' })).toBeNull();
    const surface = document.querySelector<HTMLElement>('[data-app-surface="app-1"]');
    expect(document.activeElement).toBe(surface);
    // The page keeps its own keys.
    fireEvent.keyDown(document.body, { key: 'ArrowUp' });
    fireEvent.keyDown(surface!, { key: 'ArrowUp' });
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(1));
    expect(viewAction.mock.calls[0][2]).toEqual({ action: 'shortcut', key: 'ArrowUp' });
    fireEvent.keyDown(surface!, { key: 'Escape' });
    const row = await screen.findByRole('button', { name: 'Open app counter' });
    await waitFor(() => expect(document.activeElement).toBe(row));
  });
});

describe('AppAttachmentRow full screen', () => {
  // The app surfaces work: Full screen opens the same app in the session dialog, and
  // Escape leaves full screen first, then closes the app.
  it('opens full screen from the turn, and Escape steps back to the turn, then to the row', async () => {
    const { client } = fakeClient([game(3), game(3), game(3)], accepted);
    const attachment = { view_id: 'app-1', filename: 'counter.app.json' } as unknown as IterationAttachment;
    render(
      <SessionEventsContext.Provider value={null}>
        <div data-session-surface>
          <AppAttachmentRow client={client} sid="s1" attachment={attachment} />
        </div>
      </SessionEventsContext.Provider>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Open app counter' }));
    fireEvent.click(await screen.findByRole('button', { name: 'More for Counter' }));
    fireEvent.click(screen.getByRole('button', { name: 'Full screen' }));
    expect(await screen.findByRole('dialog')).toBeInTheDocument();
    fireEvent.keyDown(window, { key: 'Escape' });
    await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
    const frame = document.querySelector<HTMLElement>('[data-app-frame="app-1"]');
    expect(frame).not.toBeNull();
    fireEvent.keyDown(frame!, { key: 'Escape' });
    expect(await screen.findByRole('button', { name: 'Open app counter' })).toBeInTheDocument();
    expect(document.querySelector('[data-app-frame="app-1"]')).toBeNull();
  });

  // An app that the person keeps out of the chat turn shows only its row there.
  it('opens an app without the inline surface full screen and closes it to the row', async () => {
    const { client } = fakeClient([], accepted);
    const attachment = { view_id: 'app-1', filename: 'counter.app.json' } as unknown as IterationAttachment;
    const known = [game(3, { surfaces: { inline: false, session: 'sidebar' } })];
    render(
      <SessionAppViewsContext.Provider value={known}>
        <SessionEventsContext.Provider value={null}>
          <div data-session-surface>
            <AppAttachmentRow client={client} sid="s1" attachment={attachment} />
          </div>
        </SessionEventsContext.Provider>
      </SessionAppViewsContext.Provider>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Open app counter' }));
    expect(await screen.findByRole('dialog')).toBeInTheDocument();
    expect(document.querySelector('[data-app-frame="app-1"]')).toBeNull();
    fireEvent.keyDown(window, { key: 'Escape' });
    await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
    expect(screen.getByRole('button', { name: 'Open app counter' })).toBeInTheDocument();
  });
});

// User rule: a disconnected app never opens. Its owner is not there to answer.
describe('a disconnected app', () => {
  const attachment = { view_id: 'app-1', filename: 'counter.app.json' } as unknown as IterationAttachment;
  const lost = () => game(3, { is_stale: true });
  const row = (client: GatewayClient, known: LiveView[], sid: string) => (
    <SessionAppViewsContext.Provider value={known}>
      <SessionEventsContext.Provider value={null}>
        <div data-session-surface>
          <AppAttachmentRow client={client} sid={sid} attachment={attachment} />
        </div>
      </SessionEventsContext.Provider>
    </SessionAppViewsContext.Provider>
  );

  it('shows its state in the transcript row and does not open from it', async () => {
    const { client, liveView } = fakeClient([game(3)], accepted);
    render(row(client, [lost()], 'lost-row'));
    const button = screen.getByRole('button', { name: 'Open app counter' });
    expect(button).toBeDisabled();
    expect(within(button).getByText('Disconnected')).toBeInTheDocument();
    fireEvent.click(button);
    await act(async () => {});
    expect(document.querySelector('[data-app-frame="app-1"]')).toBeNull();
    expect(screen.queryByRole('dialog')).toBeNull();
    expect(liveView).not.toHaveBeenCalled();
  });

  it('stays open when it disconnects, and does not open again when the transcript comes back', async () => {
    const { client } = fakeClient([game(3), game(3)], accepted);
    const first = render(row(client, [game(3)], 'lost-restore'));
    fireEvent.click(screen.getByRole('button', { name: 'Open app counter' }));
    await screen.findByRole('toolbar', { name: 'App keys' });
    first.rerender(row(client, [lost()], 'lost-restore'));
    expect(document.querySelector('[data-app-frame="app-1"]')).not.toBeNull();
    first.unmount();
    render(row(client, [lost()], 'lost-restore'));
    expect(await screen.findByRole('button', { name: 'Open app counter' })).toBeDisabled();
    expect(document.querySelector('[data-app-frame="app-1"]')).toBeNull();
  });

  it('cannot be picked from an apps list', () => {
    const onPick = vi.fn();
    render(<AppsListDialog title="Apps" empty="No app." within="session" apps={[lost()]} onPick={onPick} onClose={() => undefined} />);
    const button = screen.getByRole('button', { name: 'Open app Counter' });
    expect(button).toBeDisabled();
    expect(within(button).getByText('Disconnected')).toBeInTheDocument();
    fireEvent.click(button);
    expect(onPick).not.toHaveBeenCalled();
  });

  // User report 2026-11-29: the review app of a session said Disconnected after a gateway
  // restart, until a turn or /review ran. The open of such an app must start its owner.
  describe('that the host can connect again', () => {
    const away = () => game(3, { is_stale: true, is_reconnectable: true });

    it('opens from its row without a state word and sends one connect', async () => {
      const { client, viewAction } = fakeClient([away(), game(3)], accepted);
      render(row(client, [away()], 'away-row'));
      const button = screen.getByRole('button', { name: 'Open app counter' });
      expect(button).toBeEnabled();
      expect(within(button).queryByText('Disconnected')).toBeNull();
      fireEvent.click(button);
      await screen.findByRole('toolbar', { name: 'App keys' });
      expect(viewAction.mock.calls.map((call) => call[2])).toEqual([{ action: 'connect' }]);
      expect(screen.queryByRole('img', { name: 'Disconnected' })).toBeNull();
      expect(screen.queryByText('Connecting')).toBeNull();
    });

    it('says Disconnected in the opened app when the host refuses the connect', async () => {
      const { client, viewAction } = fakeClient([away()], async () => {
        return { is_accepted: false, reason: 'disconnected' };
      });
      render(row(client, [away()], 'away-refused'));
      fireEvent.click(screen.getByRole('button', { name: 'Open app counter' }));
      expect(await screen.findByRole('img', { name: 'Disconnected' })).toBeInTheDocument();
      expect(viewAction).toHaveBeenCalledTimes(1);
      expect(screen.queryByRole('toolbar', { name: 'App keys' })).toBeNull();
    });
  });
});

describe('AppSurface focus, names and owner loss', () => {
  it('takes the focus when it opens and gives it back to the opener when it closes', async () => {
    const { client } = fakeClient([wizard(3)], accepted);
    const opener = document.createElement('button');
    document.body.append(opener);
    opener.focus();
    const shown = open(client, null);
    await screen.findByRole('toolbar', { name: 'App keys' });
    const surface = document.querySelector<HTMLElement>('[data-app-surface="app-1"]');
    expect(document.activeElement).toBe(surface);
    shown.unmount();
    expect(document.activeElement).toBe(opener);
    opener.remove();
  });

  it('takes a key that lands on the opener behind the app', async () => {
    const { client, viewAction } = fakeClient([wizard(3)], accepted);
    const opener = document.createElement('button');
    document.body.append(opener);
    opener.focus();
    open(client, null);
    await screen.findByRole('toolbar', { name: 'App keys' });
    fireEvent.keyDown(opener, { key: 'ArrowUp' });
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(1));
    expect(viewAction.mock.calls[0][2]).toEqual({ action: 'shortcut', key: 'ArrowUp' });
    opener.remove();
  });

  it('keeps app keys after a click on a checkbox or a radio option', async () => {
    const { client, viewAction } = fakeClient([wizard(3)], accepted);
    open(client, null);
    const agree = await screen.findByRole('checkbox', { name: /I read the notes/ });
    fireEvent.click(agree);
    agree.focus();
    fireEvent.keyDown(agree, { key: 'n' });
    await waitFor(() =>
      expect(viewAction.mock.calls.map((call) => call[2])).toContainEqual({ action: 'activate', node_id: 'next' }),
    );
    const radio = screen.getByRole('radio', { name: /Production/ });
    fireEvent.click(radio);
    radio.focus();
    const before = viewAction.mock.calls.length;
    fireEvent.keyDown(radio, { key: 'ArrowUp' });
    await waitFor(() => expect(viewAction.mock.calls.length).toBeGreaterThan(before));
    expect(viewAction.mock.calls.at(-1)?.[2]).toEqual({ action: 'shortcut', key: 'ArrowUp' });
  });

  it('goes read only on a disconnected refusal and comes back live on the adopting open', async () => {
    const { hub, emit } = fakeHub();
    const { client, viewAction } = fakeClient([wizard(3), wizard(3, { is_stale: true })], async () => {
      return { is_accepted: false, reason: 'disconnected' };
    });
    open(client, hub);
    await screen.findByRole('toolbar', { name: 'App keys' });
    fireEvent.keyDown(document.body, { key: 'ArrowUp' });
    expect(await screen.findByRole('img', { name: 'Disconnected' })).toBeInTheDocument();
    // The state word says it once; the refusal adds no second word and no key works.
    expect(screen.getAllByRole('img', { name: 'Disconnected' })).toHaveLength(1);
    expect(screen.queryByRole('toolbar', { name: 'App keys' })).toBeNull();
    expect(nodeButton('next')).toHaveProperty('disabled', true);
    fireEvent.keyDown(document.body, { key: 'ArrowUp' });
    await new Promise((resolve) => setTimeout(resolve, 20));
    expect(viewAction).toHaveBeenCalledTimes(1);
    // The owner adopts the app again: the same picture, now without the stale flag.
    act(() =>
      emit({
        type: VIEW_OPEN_EVENT,
        kind: 'live',
        view_id: 'app-1',
        view: { ...wizardWire(), seq: 3 },
      } as SseEvent),
    );
    await waitFor(() => expect(screen.queryByRole('img', { name: 'Disconnected' })).toBeNull());
    expect(nodeButton('next')).toHaveProperty('disabled', false);
    // Its one key is on the Next button, so no legend shows, but the key works again.
    expect(screen.queryByRole('toolbar', { name: 'App keys' })).toBeNull();
    fireEvent.keyDown(document.body, { key: 'n' });
    await waitFor(() => expect(viewAction).toHaveBeenCalledTimes(2));
  });

  it('shows a stale open as disconnected and keeps one row for the app', async () => {
    const { hub, emit } = fakeHub();
    const { client } = fakeClient([wizard(3)], accepted);
    open(client, hub);
    await screen.findByRole('toolbar', { name: 'App keys' });
    act(() =>
      emit({ type: VIEW_OPEN_EVENT, kind: 'live', view_id: 'app-1', view: { ...wizardWire(), seq: 3, is_stale: true } } as SseEvent),
    );
    expect(await screen.findByRole('img', { name: 'Disconnected' })).toBeInTheDocument();
    expect(screen.queryByRole('toolbar', { name: 'App keys' })).toBeNull();
    act(() => emit({ type: VIEW_OPEN_EVENT, kind: 'live', view_id: 'app-1', view: { ...wizardWire(), seq: 4 } } as SseEvent));
    await waitFor(() => expect(screen.queryByRole('img', { name: 'Disconnected' })).toBeNull());
  });
});

function wizardWire() {
  const held = wizard(3);
  return {
    id: held.id,
    title: held.title,
    placement: 'attachment',
    nodes: [
      { id: 'agree', type: 'checkbox', label: 'I read the notes' },
      { id: 'next', type: 'button', label: 'Next' },
    ],
    shortcuts: [{ key: 'n', node_id: 'next' }],
  };
}

// An engine-like host: it answers each accepted change and submit with set-value
// at a new seq. A submit once sent stale values within one mount (V, A4 b).
type Deploy = { done?: string };

const DEPLOY: StoryApp<Deploy> = {
  id: 'app-1',
  title: 'Deploy',
  initial: () => ({}),
  render: (state) =>
    state.done
      ? { nodes: [{ id: 'done', type: 'status', text: state.done, tone: 'ok' }] }
      : {
          nodes: [
            { id: 'name', type: 'plaintext', label: 'Service name', is_required: true },
            {
              id: 'env',
              type: 'select',
              label: 'Environment',
              is_required: true,
              options: [
                { value: 'staging', label: 'Staging' },
                { value: 'production', label: 'Production' },
              ],
            },
            { id: 'next', type: 'button', label: 'Next', action: 'submit' },
          ],
          shortcuts: [{ key: 'n', node_id: 'next', label: 'Next' }],
        },
  act: (state, action, values) => {
    if (action.action !== 'submit') return { state };
    const missing = ['name', 'env'].filter((id) => !values[id]);
    if (missing.length > 0) {
      return {
        state,
        answer: { refuse: 'invalid', errors: Object.fromEntries(missing.map((id) => [id, 'is required'])) },
      };
    }
    const next = { done: `Deploying ${String(values.name)} to ${String(values.env)}` };
    return { state: next, answer: DEPLOY.render(next) };
  },
};

function hostOpen<S>(host: StoryAppHost<S>) {
  open(host.client, host.hub);
}

/** Wait until the host holds the change of `id` and the view has folded its set-value. */
async function changed<S>(host: StoryAppHost<S>, id: string) {
  await waitFor(() =>
    expect(host.actions.some((action) => action.action === 'change' && action.node_id === id)).toBe(true),
  );
  // Let the answer resolve after its patch frame, as on a real gateway.
  await act(async () => {
    await new Promise((resolve) => setTimeout(resolve, 0));
  });
}

async function fillDeploy(host: StoryAppHost<Deploy>) {
  hostOpen(host);
  const name = await screen.findByRole('textbox', { name: /Service name/ });
  fireEvent.change(name, { target: { value: 'sdk-api' } });
  fireEvent.blur(name);
  await changed(host, 'name');
  const staging = screen.getByRole('radio', { name: /Staging/ });
  fireEvent.click(staging);
  staging.focus();
  await changed(host, 'env');
  // The typed values give way to the view's own values, which now hold them.
  expect(host.view.seq).toBeGreaterThanOrEqual(3);
  expect(screen.getByRole('textbox', { name: /Service name/ })).toHaveValue('sdk-api');
  expect(screen.getByRole('radio', { name: /Staging/ })).toBeChecked();
  return staging;
}

describe('AppSurface against an engine-like host', () => {
  it('submits the typed values by key in the same mount', async () => {
    const host = new StoryAppHost(DEPLOY);
    const staging = await fillDeploy(host);
    fireEvent.keyDown(staging, { key: 'n' });
    await screen.findByText('Deploying sdk-api to staging');
    const submit = host.actions.find((action) => action.action === 'submit');
    expect(submit).toMatchObject({ action: 'submit', node_id: 'next', values: { name: 'sdk-api', env: 'staging' } });
  });

  it('shows an owner set-value that clears a field, as a todo list does after Add', async () => {
    const host = new StoryAppHost(TODO, { id: 'app-1' });
    hostOpen(host);
    const field = await screen.findByRole('textbox', { name: /New task/ });
    fireEvent.change(field, { target: { value: 'Buy milk' } });
    fireEvent.blur(field);
    await changed(host, 'new');
    expect(screen.getByRole('textbox', { name: /New task/ })).toHaveValue('Buy milk');
    act(() => host.push([{ op: 'set-value', node_id: 'new', value: null }]));
    await waitFor(() => expect(screen.getByRole('textbox', { name: /New task/ })).toHaveValue(''));
    fireEvent.change(screen.getByRole('textbox', { name: /New task/ }), { target: { value: 'Call Ana' } });
    fireEvent.click(nodeButton('add'));
    await screen.findByText('Call Ana');
    await waitFor(() => expect(screen.getByRole('textbox', { name: /New task/ })).toHaveValue(''));
  });
});

describe('a global app', () => {
  // A global app belongs to no session: it reads and acts on `/v1/apps` and
  // follows the fleet stream, where session frames of the same id also arrive.
  it('uses the global routes and leaves out session frames', async () => {
    const fleet = new Set<(event: SseEvent) => void>();
    const hub = {
      subscribeFleet: (listener: (event: SseEvent) => void) => {
        fleet.add(listener);
        return () => fleet.delete(listener);
      },
      subscribeFleetState: (listener: (streaming: boolean) => void) => {
        listener(true);
        return () => undefined;
      },
    } as unknown as SessionSubscriptionHub;
    const globalApp = vi.fn(async () => game(3, { scope: 'global', key: 'counter' }));
    const globalAppAction = vi.fn(async (_vid: string, action: ViewOperatorAction) => accepted(action));
    const client = { globalApp, globalAppAction } as unknown as GatewayClient;
    render(
      <SessionEventsContext.Provider value={hub}>
        <AppSurface client={client} sid={null} viewId="app-1" fallbackTitle="counter" onClose={() => undefined} />
      </SessionEventsContext.Provider>,
    );
    await screen.findByText('Pick me');
    fireEvent.click(nodeButton('inc'));
    await waitFor(() => expect(globalAppAction).toHaveBeenCalledWith('app-1', { action: 'activate', node_id: 'inc' }));
    const emit = (event: SseEvent) => act(() => fleet.forEach((listener) => listener(event)));
    emit({ type: VIEW_CLOSE_EVENT, view_id: 'app-1', session_id: 's1', result: {} });
    expect(screen.queryByRole('img', { name: 'Closed' })).toBeNull();
    emit({ type: VIEW_CLOSE_EVENT, view_id: 'app-1', result: {} });
    expect(await screen.findByRole('img', { name: 'Closed' })).toBeInTheDocument();
  });
});

describe('AppSurface log', () => {
  const logged = (log: unknown[]) => liveViewFromWire({ ...wire(3), log });

  it('shows no Log control for an empty log', async () => {
    const { client } = fakeClient([logged([]) as LiveView], async () => ({}));
    open(client, null);
    await screen.findByText('Bumped it.');
    expect(screen.queryByRole('button', { name: /^Log of/ })).toBeNull();
  });

  it('closes the open log on Escape before it closes the app', async () => {
    const onClose = vi.fn();
    const view = logged([{ seq: 1, at: 1, level: 'error', source: 'host', message: 'Callback failed' }]);
    const { client } = fakeClient([view as LiveView], async () => ({}));
    render(
      <AppSurface client={client} sid="s1" viewId="app-1" fallbackTitle="code-review" isInline onClose={onClose} />,
    );
    fireEvent.click(await screen.findByRole('button', { name: 'More for Code review, 1 log error' }));
    fireEvent.click(screen.getByRole('button', { name: /^Show log/ }));
    const panel = screen.getByRole('region', { name: 'Log of Code review' });
    fireEvent.keyDown(panel, { key: 'Escape' });
    expect(screen.queryByRole('region', { name: 'Log of Code review' })).toBeNull();
    expect(onClose).not.toHaveBeenCalled();
    fireEvent.keyDown(screen.getByRole('button', { name: 'More for Code review, 1 log error' }), { key: 'Escape' });
    expect(onClose).toHaveBeenCalledTimes(1);
  });

  // Audit report (round 2): Escape inside the log hid the focused control and left the
  // focus on the page body, so the next key no longer belonged to this app.
  it('gives the focus back to the band menu when Escape closes the log from inside it', async () => {
    const view = logged([
      { seq: 1, at: 1, level: 'error', source: 'host', message: 'Callback failed', detail: 'Traceback' },
    ]);
    const { client } = fakeClient([view as LiveView], async () => ({}));
    render(<AppSurface client={client} sid="s1" viewId="app-1" fallbackTitle="code-review" isInline onClose={vi.fn()} />);
    fireEvent.click(await screen.findByRole('button', { name: 'More for Code review, 1 log error' }));
    fireEvent.click(screen.getByRole('button', { name: /^Show log/ }));
    const inside = within(screen.getByRole('region', { name: 'Log of Code review' })).getAllByRole('button')[0]!;
    inside.focus();
    fireEvent.keyDown(inside, { key: 'Escape' });
    expect(screen.queryByRole('region', { name: 'Log of Code review' })).toBeNull();
    expect(document.activeElement).toBe(screen.getByRole('button', { name: 'More for Code review, 1 log error' }));
  });
});

// User report: return to a session and continue its review without sharing drafts.
it('restores one review after another session uses the same node ids', async () => {
  const host = fakeClient([], async () => ({ seq: 2 }));
  host.liveView.mockImplementation(async () => view(1));
  const surface = (sid: string) => <AppSurface key={sid} client={host.client} sid={sid} viewId="resume-review" fallbackTitle="Review" onClose={() => undefined} />;
  const mounted = render(surface('resume-a'));
  await screen.findByRole('button', { name: 'Split' });
  fireEvent.click(screen.getByRole('button', { name: 'Split' }));
  fireEvent.click(screen.getByRole('button', { name: 'Wrap' }));
  fireEvent.click(screen.getByRole('button', { name: 'Files' }));
  fireEvent.click(screen.getByRole('button', { name: 'Open src/a.ts' }));
  fireEvent.click(screen.getByRole('button', { name: 'Comment on src/a.ts line 1' }));
  fireEvent.click(screen.getByRole('button', { name: 'Add comment' }));
  fireEvent.change(screen.getByRole('textbox'), { target: { value: 'Only session A' } });
  mounted.rerender(surface('resume-b'));
  await screen.findByRole('button', { name: 'Split' });
  expect(screen.getByRole('button', { name: 'Unified' })).toHaveAttribute('aria-pressed', 'true');
  expect(screen.queryByRole('textbox')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Fold src/a.ts' }));
  mounted.rerender(surface('resume-a'));
  await screen.findByRole('button', { name: 'Split' });
  expect(screen.getByRole('button', { name: 'Split' })).toHaveAttribute('aria-pressed', 'true');
  expect(screen.getByRole('button', { name: 'Wrap' })).toHaveAttribute('aria-pressed', 'true');
  expect(screen.getByRole('textbox')).toHaveValue('Only session A');
  expect(screen.getByRole('button', { name: 'Open src/a.ts' })).toHaveAttribute('aria-current', 'true');
  expect(screen.getByRole('button', { name: 'Fold src/a.ts' })).toBeInTheDocument();
});

// User report: switching sessions must not blank a review while its fresh read waits.
describe('review return paint', () => {
  it('keeps the acknowledged app visible while it reads the same session again', async () => {
    let finish: ((value: LiveView | null) => void) | undefined;
    const client = {
      base: 'http://review-return-paint',
      liveView: vi.fn().mockResolvedValueOnce(view(3)).mockImplementationOnce(() => new Promise<LiveView | null>((resolve) => { finish = resolve; })),
      liveViewLog: vi.fn(),
    } as unknown as GatewayClient;
    const first = open(client, null);
    expect(await screen.findByText('Bumped it.')).toBeInTheDocument();
    first.unmount();
    open(client, null);
    expect(screen.getByText('Bumped it.')).toBeInTheDocument();
    const fresh = wire(4);
    fresh.nodes[0].threads[0].messages[0].body = 'Fresh gateway message';
    await act(async () => finish?.(liveViewFromWire(fresh)));
    expect(await screen.findByText('Fresh gateway message')).toBeInTheDocument();
  });
});

// User report: a returning review must not wait for the app list to load twice.
it('keeps the session app available while its returning list read waits', async () => {
  const { hub } = fakeHub();
  const client = {
    base: 'http://review-list-return',
    liveViews: vi.fn().mockResolvedValueOnce([view(3)]).mockImplementationOnce(() => new Promise(() => {})),
  } as unknown as GatewayClient;
  function Apps() {
    const [loaded, setLoaded] = useState(false);
    const onRead = useCallback(() => setLoaded(true), []);
    const views = useLiveViews(client, hub, 'review-list-session', undefined, onRead);
    const apps = useSessionAppList(client, 'review-list-session', views, loaded);
    return <AppsListDialog title="Apps" empty="No app." within="session" apps={apps} onPick={() => undefined} onClose={() => undefined} />;
  }
  const first = render(<Apps />);
  expect(await screen.findByRole('button', { name: 'Open app Code review' })).toBeInTheDocument();
  first.unmount();
  render(<Apps />);
  expect(screen.getByRole('button', { name: 'Open app Code review' })).toBeInTheDocument();
});

// User decision: the header holds what the app declares, and the state is a dot.
it('shows the header nodes that an app declares in its header, and the other nodes in the body', async () => {
  const raw = wire(3);
  const withState = () => {
    const parsed = liveViewFromWire({
      ...raw,
      header: ['notice'],
      nodes: [
        { id: 'notice', type: 'status', text: 'AI review in progress', tone: 'running' },
        ...raw.nodes,
        { id: 'other', type: 'status', text: 'Two files left', tone: 'idle' },
      ],
    });
    if (!parsed) throw new Error('fixture must parse');
    return parsed;
  };
  const pane = render(
    <SessionEventsContext.Provider value={null}>
      <div data-session-surface>
        <AppSurface
          client={fakeClient([withState()], async () => ({})).client}
          sid="s1"
          viewId="app-1"
          fallbackTitle="code-review"
          isPane
          onClose={() => undefined}
        />
      </div>
    </SessionEventsContext.Provider>,
  );
  const state = await screen.findByText('AI review in progress');
  expect(screen.getAllByText('AI review in progress')).toHaveLength(1);
  expect(state.closest('header')).not.toBeNull();
  expect(state.closest('[data-app-surface]')).toBeNull();
  expect(screen.getByText('Two files left').closest('[data-app-surface]')).not.toBeNull();
  expect(screen.getByRole('img', { name: 'Connected' })).toBeInTheDocument();
  pane.unmount();
  open(fakeClient([withState()], async () => ({})).client, null);
  const inBand = await screen.findByText('AI review in progress');
  expect(inBand.closest('[data-app-surface]')).toBeNull();
});

it('keeps the app draft from the snapshot when an old open is replayed', async () => {
  const old = wire(1);
  const current = appSummary(view(9, 'My draft'));
  let receive: (event: SseEvent) => void = () => {};
  const hub = {
    subscribeSession: (_sid: string, listener: typeof receive) => {
      receive = listener;
      listener(attached(_sid));
      return () => {};
    },
  } as unknown as SessionSubscriptionHub;
  const client = { base: 'http://view-replay.test', liveViews: async () => [current] } as unknown as GatewayClient;
  function Probe() {
    const apps = useSessionViews(client, 's1', hub, undefined).sessionAppViews;
    return <span>{apps[0]?.drafts?.[0]?.body ?? '(no draft)'}{apps[0]?.is_disconnected ? ' (disconnected)' : ''}</span>;
  }
  render(<Probe />);
  await screen.findByText('My draft');
  act(() => receive({ type: 'view.open', kind: 'live', view_id: old.id, view: old }));
  expect(screen.getByText('My draft')).toBeVisible();
  act(() => receive({ type: 'view.open', kind: 'live', view_id: old.id, seq: 10,
    view: { ...wire(9), is_stale: true } }));
  expect(screen.getByText('My draft (disconnected)')).toBeVisible();
});
