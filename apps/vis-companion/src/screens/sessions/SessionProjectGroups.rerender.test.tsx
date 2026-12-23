// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { memo, type ComponentProps } from 'react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { STORY_FLEET_CONNS, STORY_NEWER_PROJECT } from '../../dev/story-data';
import type { GatewayClient } from '../../lib/gateway';
import type { Session, SessionGroup } from '../../lib/wire.generated';
import { MachineSpaces, ProjectGroup, type SessionRowsContext } from './SessionProjectGroups';
import { sessionGroup } from '../../test-wire';

const renders = vi.hoisted(() => new Map<string, number>());

// Count the renders of each row behind the same memo as the real row.
vi.mock('../../components/SessionList', async (importOriginal) => {
  const actual = await importOriginal<typeof import('../../components/SessionList')>();
  const Counted = memo((props: ComponentProps<typeof actual.SessionRow>) => {
    renders.set(props.session.id, (renders.get(props.session.id) ?? 0) + 1);
    return <actual.SessionRow {...props} />;
  });
  return { ...actual, SessionRow: Counted };
});

const conn = STORY_FLEET_CONNS[0];
const ROOT = STORY_NEWER_PROJECT.root;
const GROUP = 'busy-group';

function row(id: string): Session {
  return {
    ...STORY_NEWER_PROJECT.rows[0],
    id, title: id, group_ids: [GROUP], live: false, is_awaiting_input: false,
    awaiting_input_count: 0, is_unread: false, unread_answers: 0, archived_at: null,
  };
}

function mount({ carried = false } = {}) {
  const server = { rows: Array.from({ length: 12 }, (_, index) => row(`filed-${index}`)) };
  const group: SessionGroup = sessionGroup({
    id: GROUP, name: 'Busy work', color: 'blue',
    session_count: server.rows.length,
  });
  const wall = () => ({
    groups: [structuredClone(group)], total: 1,
    session_total: server.rows.length, offset: 0, limit: null, has_more: false,
  });
  // Each read answers with fresh copies, as the gateway does.
  const client = {
    base: conn.url,
    heldProjectPage: () => null,
    heldSessionGroups: () => null,
    // The wall the last fleet head carried, or none, as from an older gateway.
    headSessionGroups: vi.fn(() => (carried ? wall() : null)),
    isSessionDeleted: () => false,
    listProjectPage: vi.fn(async () => ({
      rows: [], total: 0, awaiting: [], grouped: structuredClone(server.rows), nextCursor: '',
    })),
    listSessionGroups: vi.fn(async () => wall()),
    prefetchTranscript: vi.fn(),
  };
  const context: SessionRowsContext = {
    getClient: () => client as unknown as GatewayClient,
    drafts: {}, needle: '', openRow: null, previewId: null, preview: null,
    actions: {
      commands: { open: vi.fn(), rename: vi.fn(async () => {}), requestDelete: vi.fn(), toggleStar: vi.fn() },
      deletion: { target: null, isBusy: false, error: null, confirm: vi.fn(), cancel: vi.fn() },
    },
  };
  let revision = 0;
  let isVisible = true;
  const project = () => (
    <>
    <MachineSpaces
      projects={[{ root: ROOT, label: 'Project', projectId: STORY_NEWER_PROJECT.projectId,
        sessions: [], tally: { count: 0, live: 0, awaiting: 0, unread: 0 } }]}
      machine={{ conn, sessions: [] }}
      context={context}
      reading={{ pageSize: 10, isVisible, revision, reads: revision }}
      creation={{ state: null, start: vi.fn(async () => {}), importSnapshot: vi.fn() }}
      newSessionIn={{ root: ROOT, name: 'Project' }}
    />
    <ProjectGroup
      group={{ root: ROOT, label: 'Project', projectId: STORY_NEWER_PROJECT.projectId,
        sessions: [], tally: { count: 0, live: 0, awaiting: 0, unread: 0 } }}
      machine={{ conn, sessions: [] }}
      context={context}
      reading={{ pageSize: 10, isVisible, revision, reads: revision }}
      creation={{ state: null, start: vi.fn(async () => {}), importSnapshot: vi.fn() }}
      initiallyOpen
    />
    </>
  );
  // The reader opened the group: its rows are what these tests count.
  const view = render(project());
  return {
    server, client,
    /** The list is hidden behind a transcript, or shown again. */
    async show(next: boolean) {
      isVisible = next;
      view.rerender(project());
      await act(async () => {});
    },
    /** A fleet read moved this machine: the page and the groups are read again. */
    async refresh() {
      const pages = client.listProjectPage.mock.calls.length;
      const walls = client.listSessionGroups.mock.calls.length;
      revision += 1;
      view.rerender(project());
      await waitFor(() => {
        expect(client.listProjectPage.mock.calls.length).toBeGreaterThan(pages);
        expect(client.listSessionGroups.mock.calls.length).toBeGreaterThan(walls);
      });
      await act(async () => {});
    },
    /** A fleet read moved this machine: wait for the page read only. */
    async move() {
      const pages = client.listProjectPage.mock.calls.length;
      revision += 1;
      view.rerender(project());
      await waitFor(() => expect(client.listProjectPage.mock.calls.length).toBeGreaterThan(pages));
      await act(async () => {});
    },
  };
}

beforeEach(() => { localStorage.clear(); renders.clear(); });
afterEach(() => { cleanup(); vi.restoreAllMocks(); });

// Regression, user report in this Vis session: a project fold felt slow. A collapse gave
// every row new commands, so each row rendered again before the fold could move.
it('collapses a project without a new render of its rows', async () => {
  mount();
  await waitFor(() => expect(document.querySelectorAll('[data-session-id]')).toHaveLength(12));
  await act(async () => {});
  const before = new Map(renders);

  fireEvent.click(screen.getByRole('button', { name: 'Collapse Project' }));
  expect(renders).toEqual(before);
});

// Regression: each revalidation re-rendered every row of a band and blocked a fast scroll.
describe('session group revalidation', () => {
  it('keeps unchanged rows of an open group from rendering again', async () => {
    const { server, refresh } = mount();
    await waitFor(() => expect(document.querySelectorAll('[data-session-id]')).toHaveLength(12));
    await act(async () => {});
    const before = new Map(renders);

    await refresh();
    expect(renders).toEqual(before);

    server.rows = server.rows.map((session) =>
      session.id === 'filed-3' ? { ...session, title: 'Renamed elsewhere' } : session);
    await refresh();
    for (const [id, count] of renders) {
      expect([id, count]).toEqual([id, (before.get(id) ?? 0) + (id === 'filed-3' ? 1 : 0)]);
    }
  });

  // Regression, user report in this Vis session: a window resized across the desk rail
  // with a session open hides and shows the list, and each show read every project's
  // wall twice. The fleet read on show moves `reads`, and that alone reads the wall.
  it('reads the wall for a new fleet read, not for showing again', async () => {
    const { client, show, refresh } = mount();
    await waitFor(() => expect(client.listSessionGroups).toHaveBeenCalledTimes(1));

    await show(false);
    await show(true);
    expect(client.listSessionGroups).toHaveBeenCalledTimes(1);

    await refresh();
    expect(client.listSessionGroups).toHaveBeenCalledTimes(2);
  });

  // Regression, user report in this Vis session: each fleet read made every project on
  // the screen read its own wall, one request for each project. The head carries them.
  it('takes the live wall from the fleet head, without a read of its own', async () => {
    const { client, move } = mount({ carried: true });
    await waitFor(() => expect(document.querySelectorAll('[data-session-id]')).toHaveLength(12));
    const asked = client.headSessionGroups.mock.calls.length;

    await move();
    expect(client.headSessionGroups.mock.calls.length).toBeGreaterThan(asked);
    expect(client.listSessionGroups).not.toHaveBeenCalled();
  });
});
