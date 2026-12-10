// @vitest-environment jsdom
import { act, screen } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import type { SseEvent } from '../lib/types';
import { STORY_GOAL } from '../dev/story-data';
import { GatewayClient } from '../lib/gateway';
import { listSession, renderSessionsScreen, sessionsWindow } from './sessions-screen-harness';

/** Let every poll, repaint and effect that fits inside `ms` happen. */
const settle = async (ms = 0) => {
  await act(async () => {
    await vi.advanceTimersByTimeAsync(ms);
  });
};

// The read this list owns is the fleet window — the one WITHOUT a `root=`, since a
// project's page is a read of its own (`GatewayClient.listProjectPage`).
const listReads = (requests: { path: string }[]) =>
  requests.filter(
    (request) => request.path.startsWith('/v1/sessions?') && !request.path.includes('root='),
  ).length;

/**
 * A test hub for fleet events from `GET /v1/attach?fleet=true`.
 * The list uses the stream status to set its refresh rate.
 */
function fleetHub() {
  let deliver: ((event: SseEvent) => void) | null = null;
  let report: ((streaming: boolean) => void) | null = null;
  return {
    hub: {
      gatewayUrl: '',
      subscribeFleet(listener: (event: SseEvent) => void) {
        deliver = listener;
        return () => {
          deliver = null;
        };
      },
      subscribeFleetState(listener: (streaming: boolean) => void) {
        report = listener;
        listener(true);
        return () => {
          report = null;
        };
      },
    },
    /** Inject from a fetch callback already running inside the test's act scope. */
    dispatch: (event: SseEvent) => deliver?.(event),
    emit: async (event: SseEvent) => {
      await act(async () => {
        deliver?.(event);
      });
    },
    /** The stream dropped (or came back): the list's safety net changes cadence. */
    streaming: async (live: boolean) => {
      await act(async () => {
        report?.(live);
      });
    },
  };
}

let restore = () => {};

// Regression, user report in this Vis session (paraphrased: "the companion is slow,
// it keeps refreshing and struggling to see over the network"): the ONLY way this list
// learned that a run had started, parked on a human or ended was to re-read its whole
// window every five seconds — a payload whose ETag any one active session invalidates,
// so a phone paid the window over and over to discover a single boolean.
describe('a session list carried by the fleet stream', () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    restore();
    vi.useRealTimers();
  });

  const oneRow = (fleet: ReturnType<typeof fleetHub>) => {
    const view = renderSessionsScreen({
      machines: [{ sessions: [listSession({ id: 's1', title: 'First' })] }],
      subscriptions: fleet.hub as never,
    });
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    return view;
  };

  it('shows a turn started while away before the fleet stream reconnects', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(200);
    window.dispatchEvent(new Event('pagehide'));
    view.setRows(0, [listSession({ id: 's1', title: 'First', live: true, current_turn_id: 'started-away' })]);
    window.dispatchEvent(new Event('pageshow'));
    await settle(350);
    expect(screen.getByText('LIVE')).toBeVisible();
  });

  it('reads the head once when wake and stream ready arrive together', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(200);
    const before = listReads(view.requests);
    window.dispatchEvent(new Event('pagehide'));
    window.dispatchEvent(new Event('pageshow'));
    await fleet.emit({ type: 'stream.ready' });
    await settle(1_000);
    expect(listReads(view.requests)).toBe(before + 1);
  });

  it('removes a remotely deleted row immediately and keeps its neighbour', async () => {
    const fleet = fleetHub();
    const view = renderSessionsScreen({
      machines: [
        {
          sessions: [
            listSession({ id: 's1', title: 'First' }),
            listSession({ id: 's2', title: 'Second' }),
          ],
        },
        { sessions: [listSession({ id: 's1', title: 'Other machine' })] },
      ],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(200);
    const read = listReads(view.requests);
    await fleet.emit({ type: 'session.deleted', session_id: 's1' });
    await fleet.emit({ type: 'session.deleted', session_id: 's1' });
    expect(screen.queryByText('First')).toBeNull();
    expect(screen.getByText('Second')).toBeVisible();
    expect(listReads(view.requests)).toBe(read);
    expect(new GatewayClient(view.conns[1]!).isSessionDeleted('s1')).toBe(false);
  });

  // Regression, user report in this Vis session (paraphrased: "a forked session takes
  // a while to show in its group"): a fork announced nothing on the fleet stream, so
  // the list learned of the new row only at its next poll.
  it('reads the window at once when another client creates or forks a session', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(200);
    const read = listReads(view.requests);

    view.setRows(0, [
      listSession({ id: 'fork', title: 'Forked session' }),
      listSession({ id: 's1', title: 'First' }),
    ]);
    await fleet.emit({ type: 'session.created', session_id: 'fork' });
    await settle(200);

    expect(listReads(view.requests)).toBe(read + 1);
    expect(screen.getByText('Forked session')).toBeVisible();
  });

  // A created session names its project root on the frame, so only that project
  // reads its page again; a neighbour project keeps the page it holds.
  it('reads only the page of the project where a session was created', async () => {
    const fleet = fleetHub();
    const view = renderSessionsScreen({
      machines: [
        {
          sessions: [
            listSession({ id: 'a1', title: 'Alpha', root: '/work/alpha' }),
            listSession({ id: 'b1', title: 'Beta', root: '/work/beta' }),
          ],
        },
      ],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(200);
    // A project's own reads: its page and its wall of groups, both by `root=`.
    const pageReads = (root: string) =>
      view.requests.filter((request) =>
        request.path.includes(`root=${encodeURIComponent(root)}`)).length;
    const alpha = pageReads('/work/alpha');
    const beta = pageReads('/work/beta');
    const read = listReads(view.requests);

    view.setRows(0, [
      listSession({ id: 'a2', title: 'Alpha fork', root: '/work/alpha' }),
      listSession({ id: 'a1', title: 'Alpha', root: '/work/alpha' }),
      listSession({ id: 'b1', title: 'Beta', root: '/work/beta' }),
    ]);
    await fleet.emit({ type: 'session.created', session_id: 'a2', root: '/work/alpha' } as SseEvent);
    await settle(200);

    expect(listReads(view.requests)).toBe(read + 1);
    expect(pageReads('/work/alpha')).toBeGreaterThan(alpha);
    expect(beta).toBeGreaterThan(0);
    expect(pageReads('/work/beta')).toBe(beta);
    expect(screen.getByText('Alpha fork')).toBeVisible();
  });
  it('does not let an older in-flight window resurrect a deleted row', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(200);
    view.holdList();
    await settle(30_000);
    await fleet.emit({ type: 'session.deleted', session_id: 's1' });
    view.releaseList();
    await settle();
    expect(screen.queryByText('First')).toBeNull();
    expect(new GatewayClient(view.conns[0]!).cachedSessions()).toEqual([]);
  });

  it('repairs a deletion missed while the fleet stream was disconnected', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(200);
    await fleet.streaming(false);
    view.setRows(0, []);
    await fleet.emit({ type: 'stream.ready' });
    await settle(200);
    expect(screen.queryByText('First')).toBeNull();
  });

  it('refreshes live status without overriding recency order', async () => {
    const fleet = fleetHub();
    const recent = listSession({
      id: 'recent', title: 'Recent', modified_at: new Date(6000).toISOString(),
    });
    const older = listSession({
      id: 'older', title: 'Older', modified_at: new Date(1000).toISOString(),
    });
    const rowOrder = () => Array.from(
      document.querySelectorAll<HTMLElement>('[data-session-id]'),
      (row) => row.dataset.sessionId,
    );
    const view = renderSessionsScreen({
      machines: [{ sessions: [recent, older] }],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(200);
    const read = listReads(view.requests);
    view.setRows(0, [{ ...older, live: true, current_turn_id: 'turn-old' }, recent]);

    await fleet.emit({
      type: 'session.status',
      session_id: 'older',
      is_live: true,
      current_turn_id: 'turn-old',
    });
    await settle(200);
    expect(listReads(view.requests)).toBe(read + 1);
    expect(rowOrder()).toEqual(['recent', 'older']);

    // Another status for the same live run only changes its badges, not its rank.
    await fleet.emit({
      type: 'session.status',
      session_id: 'older',
      is_live: true,
      current_turn_id: 'turn-old',
      is_awaiting_input: true,
    });
    await settle(200);
    expect(listReads(view.requests)).toBe(read + 1);

    view.setRows(0, [recent, older]);
    await fleet.emit({ type: 'session.status', session_id: 'older', is_live: false });
    await settle(200);
    expect(rowOrder()).toEqual(['recent', 'older']);
    expect(listReads(view.requests)).toBe(read + 2);
  });

  // A phone shows a session over the hidden list. When its run ends, the list reads its
  // new order then, so it does not move when the person goes back to it.
  it('reorders a hidden list when a run ends', async () => {
    const fleet = fleetHub();
    const recent = listSession({
      id: 'recent', title: 'Recent', modified_at: new Date(6000).toISOString(),
    });
    const older = listSession({
      id: 'older', title: 'Older', modified_at: new Date(1000).toISOString(),
    });
    const rowOrder = () => Array.from(
      document.querySelectorAll<HTMLElement>('[data-session-id]'),
      (row) => row.dataset.sessionId,
    );
    const view = renderSessionsScreen({
      machines: [{ sessions: [recent, older] }],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(200);
    view.setVisible(false);
    await settle(200);
    const read = listReads(view.requests);

    // A live status on a hidden list changes nothing yet.
    await fleet.emit({
      type: 'session.status', session_id: 'older', is_live: true, current_turn_id: 't1',
    });
    await settle(200);
    expect(listReads(view.requests)).toBe(read);

    view.setRows(0, [{ ...older, modified_at: new Date(9000).toISOString() }, recent]);
    await fleet.emit({ type: 'session.status', session_id: 'older', is_live: false });
    await settle(200);
    expect(listReads(view.requests)).toBe(read + 1);
    expect(rowOrder()).toEqual(['older', 'recent']);

    // A changed order setting reads the list too.
    await fleet.emit({ type: 'settings.changed' });
    await settle(200);
    expect(listReads(view.requests)).toBeGreaterThan(read + 1);
  });

  it('updates the input count of an idle leader without a window read', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(200);
    const read = listReads(view.requests);
    const inputCount = (count: number) => fleet.emit({
      type: 'session.status',
      session_id: 's1',
      is_live: false,
      is_awaiting_input: count > 0,
      awaiting_input_count: count,
      current_turn_id: null,
    });

    await inputCount(3);
    expect(screen.getByText('HITL ×3')).toBeVisible();
    await inputCount(1);
    expect(screen.getByText('HITL')).toBeVisible();
    await inputCount(0);
    expect(screen.queryByText('HITL')).toBeNull();
    await settle(200);
    expect(listReads(view.requests)).toBe(read);
  });

  it('paints a run the stream announced without waiting for the window read', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(50);
    expect(screen.getByText('First')).toBeVisible();
    expect(screen.queryByText('LIVE')).toBeNull();
    const read = listReads(view.requests);

    await fleet.emit({
      type: 'session.status',
      session_id: 's1',
      is_live: true,
      is_awaiting_input: false,
      current_turn_id: 't1',
    });

    expect(screen.getByText('LIVE')).toBeVisible();
    expect(listReads(view.requests)).toBe(read);
  });

  // Regression, Vis session 448b3266-8836-4115-9cf5-6ed0679aa2f9: a settled fleet
  // frame painted NEW from metadata alone, before the finished transcript was warm.
  it('reads the settled row before replacing LIVE with its finished state', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(50);

    await fleet.emit({
      type: 'session.status',
      session_id: 's1',
      is_live: true,
      is_awaiting_input: false,
      current_turn_id: 't1',
    });
    const read = listReads(view.requests);

    await fleet.emit({
      type: 'session.status',
      session_id: 's1',
      is_live: false,
      is_awaiting_input: false,
      current_turn_id: null,
    });
    await settle(200);

    expect(listReads(view.requests)).toBeGreaterThan(read);
  });

  // Regression, Vis session 16bf3af0-3dc5-45fe-bc6c-1cf6395b6bc5: a form answered while
  // the list stood behind the session kept its group's HITL badge. The read on return
  // carried the cleared flag, but the row comparison ignored it and kept the old row.
  it('clears a group HITL badge that was answered while the list was hidden', async () => {
    const fleet = fleetHub();
    const parked = listSession({
      id: 'p1',
      title: 'Parked',
      group_id: 'g1',
      live: true,
      status: 'running',
      current_turn_id: 't1',
      is_awaiting_input: true,
      awaiting_input_count: 1,
    });
    const view = renderSessionsScreen({
      machines: [
        {
          sessions: [parked],
          groups: [
            { id: 'g1', project_id: null, name: 'Waiting work', color: 'blue', session_count: 1 },
          ],
        },
      ],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(500);
    const band = () => screen.getByRole('button', { name: /^(Collapse|Expand) Waiting work$/ });
    expect(band()).toHaveTextContent('HITL');

    view.setVisible(false);
    view.setRows(0, [{ ...parked, is_awaiting_input: false, awaiting_input_count: 0 }]);
    await settle(1_000);
    view.setVisible(true);
    await settle(1_000);

    expect(band()).not.toHaveTextContent('HITL');
    expect(band()).toHaveTextContent('LIVE');
  });

  it("takes a row's new title from the frame alone", async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(50);
    const read = listReads(view.requests);

    await fleet.emit({
      type: 'session.title_updated',
      session_id: 's1',
      title: 'Renamed by the engine',
    });

    expect(screen.getByText('Renamed by the engine')).toBeVisible();
    expect(listReads(view.requests)).toBe(read);
  });

  // Regression, Vis session 27689168-9320-46fa-b015-8dce5a2c80c8: a title event
  // copied into every watched session's replay ring temporarily gave those sibling
  // rows the renamed session's title because `session_id` names the ring, not the subject.
  it("takes a copied title frame's subject from titled_session_id", async () => {
    const fleet = fleetHub();
    const view = renderSessionsScreen({
      machines: [
        {
          sessions: [
            listSession({ id: 's1', title: 'First' }),
            listSession({ id: 's2', title: 'Second' }),
          ],
        },
      ],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(50);

    await fleet.emit({
      type: 'session.title_updated',
      session_id: 's2',
      titled_session_id: 's1',
      title: 'First renamed',
    });

    expect(screen.getByText('First renamed')).toBeVisible();
    expect(screen.getByText('Second')).toBeVisible();
  });

  // A frame about a session this window does not hold is news about MEMBERSHIP, and
  // where that row belongs is the gateway's arithmetic, never this device's.
  it('re-reads the window for a session it does not hold', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(50);
    const read = listReads(view.requests);

    await fleet.emit({
      type: 'session.status',
      session_id: 'somewhere-else',
      is_live: true,
      is_awaiting_input: false,
      current_turn_id: 't9',
    });
    await settle(200);

    expect(listReads(view.requests)).toBeGreaterThan(read);
  });

  it.each([false, true])(
    'shows arriving sessions automatically (empty window: %s)',
    async (empty) => {
      const fleet = fleetHub();
      const first = listSession({ id: 's1', title: 'First' });
      const view = renderSessionsScreen({
        machines: [{ sessions: empty ? [] : [first] }],
        subscriptions: fleet.hub as never,
      });
      restore = view.restore;
      fleet.hub.gatewayUrl = view.conns[0]!.url;
      await settle(200);
      const focused = document.querySelector<HTMLElement>('[data-session-id="s1"]');
      focused?.focus();

      const arriving = listSession({
        id: 'arriving',
        title: 'Arriving session',
        live: true,
        modified_at: new Date('2025-05-01T10:00:00Z').toISOString(),
      });
      view.setRows(0, empty ? [arriving] : [arriving, { ...first, title: 'First revised' }]);
      await fleet.emit({
        type: 'session.status',
        session_id: 'arriving',
        is_live: true,
        is_awaiting_input: false,
        current_turn_id: 'arriving-turn',
      });
      await settle(200);

      expect(screen.getByText('Arriving session')).toBeVisible();
      expect(Array.from(document.querySelectorAll('[data-session-id]'), (row) =>
        row.getAttribute('data-session-id'))).toEqual(empty ? ['arriving'] : ['arriving', 's1']);
      expect(screen.queryByText(/new updates?/i)).not.toBeInTheDocument();
      if (!empty) {
        expect(screen.getByText('First revised')).toBeVisible();
        expect(document.activeElement).toBe(focused);
      }
    },
  );

  it.each([false, true])(
    'refreshes remote groups with an unchanged session window (empty groups: %s)',
    async (empty) => {
      const fleet = fleetHub();
      const original = {
        id: 'g1',
        project_id: null,
        name: 'Original group',
        color: 'blue',
        position: 0,
        session_count: 0,
      };
      const view = renderSessionsScreen({
        machines: [{
          sessions: [listSession({ id: 's1', title: 'First' })],
          groups: empty ? [] : [original],
        }],
        subscriptions: fleet.hub as never,
      });
      restore = view.restore;
      fleet.hub.gatewayUrl = view.conns[0]!.url;
      await settle(200);
      if (!empty) expect(screen.getByText('Original group')).toBeVisible();

      view.setGroups(0, [{ ...original, name: 'Arriving group' }]);
      await settle(30_000);
      expect(screen.getByText('Arriving group')).toBeVisible();
      expect(screen.queryByText('Original group')).not.toBeInTheDocument();
      expect(screen.getByText('First')).toBeVisible();

      view.setGroups(0, [{ ...original, name: 'Renamed group' }]);
      await settle(30_000);
      expect(screen.getByText('Renamed group')).toBeVisible();
      expect(screen.queryByText('Arriving group')).not.toBeInTheDocument();

      view.setGroups(0, []);
      await settle(30_000);
      expect(screen.queryByText('Renamed group')).not.toBeInTheDocument();
      expect(screen.getByText('First')).toBeVisible();
      expect(screen.queryByText(/new updates?/i)).not.toBeInTheDocument();
    },
  );

  // A long-running goal must not stay IDLE because its start crossed a list read
  // or happened while the fleet connection was down.
  it('refreshes current status when the fleet stream is ready', async () => {
    const fleet = fleetHub();
    const row = listSession({ id: 's1', title: 'First', live: false, goal: STORY_GOAL });
    const view = renderSessionsScreen({
      machines: [{ sessions: [row] }],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(200);
    expect(screen.queryByText('LIVE')).toBeNull();
    await fleet.streaming(false);
    view.setRows(0, [{ ...row, live: true, current_turn_id: 'goal-turn' }]);
    const read = listReads(view.requests);
    await fleet.streaming(true);
    await fleet.emit({ type: 'stream.ready' });
    await settle(200);
    expect(listReads(view.requests)).toBeGreaterThan(read);
    expect(screen.getByText('LIVE')).toBeVisible();
  });

  it('does not overwrite a reconnect snapshot with an older cold response', async () => {
    const fleet = fleetHub();
    const row = listSession({ id: 's1', title: 'First', live: false, goal: STORY_GOAL });
    const routes: Record<string, unknown> = {};
    const view = renderSessionsScreen({
      machines: [{ sessions: [row], holdsList: true, routes }],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle();
    routes['/v1/sessions'] = sessionsWindow(
      [{ ...row, live: true }],
      new URL('http://gateway.example.com/v1/sessions'),
    );
    await fleet.emit({ type: 'stream.ready' });
    await settle(200);
    expect(screen.getByText('LIVE')).toBeVisible();
    view.releasePages();
    await settle();
    expect(screen.getByText('LIVE')).toBeVisible();
  });

  // Regression, user report in this Vis session: a window resized across the desk rail
  // with a session open hides and shows this list. Each show read the window twice: the
  // load on show, and again for the stream report that a list gets when it subscribes.
  // Each window read makes every project read its wall again.
  it('reads the window once when the list shows again beside a live stream', async () => {
    const fleet = fleetHub();
    const view = renderSessionsScreen({
      machines: [{ sessions: [listSession({ id: 's1', title: 'First' })] }],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(200);
    const before = listReads(view.requests);

    view.setVisible(false);
    view.setVisible(true);
    await settle(1_000);
    expect(listReads(view.requests)).toBe(before + 1);

    // A stream that starts again can have missed frames: that still reads the window.
    await fleet.streaming(false);
    await fleet.streaming(true);
    await fleet.emit({ type: 'stream.ready' });
    await settle(1_000);
    expect(listReads(view.requests)).toBe(before + 2);
  });

  it('does not count superseded read failures against a newer successful connection', async () => {
    const fleet = fleetHub();
    const rejectReads: (() => void)[] = [];
    const holdFailure = () =>
      new Promise<ReturnType<typeof listSession>[]>((_resolve, reject) => {
        rejectReads.push(() => reject(new Error('obsolete read')));
      });
    const read = vi.spyOn(GatewayClient.prototype, 'listSessions')
      .mockImplementationOnce(holdFailure);
    const view = renderSessionsScreen({
      machines: [{ sessions: [listSession({ id: 's1', title: 'First', live: true })] }],
      subscriptions: fleet.hub as never,
    });
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    restore = () => {
      read.mockRestore();
      view.restore();
    };
    await settle(200);
    expect(rejectReads).toHaveLength(1);
    view.setVisible(false);
    view.setVisible(true);
    await settle(200);
    expect(screen.getByText('LIVE')).toBeVisible();
    await act(async () => {
      for (const reject of rejectReads) reject();
    });
    expect(screen.queryByText('obsolete read')).toBeNull();
    expect(screen.getByText('LIVE')).toBeVisible();
    // One genuine failure is still only a blip, not the second failure of an outage.
    read.mockRejectedValueOnce(new Error('current blip'));
    await fleet.streaming(false);
    await settle(5_000);
    expect(screen.getByText('LIVE')).toBeVisible();
  });

  it.each([false, true])('does not let a stale list erase a goal start (cold=%s)', async (cold) => {
    const fleet = fleetHub();
    const row = listSession({ id: 's1', title: 'First', live: false, goal: STORY_GOAL });
    const routes: Record<string, unknown> = {};
    const view = renderSessionsScreen({
      machines: [{ sessions: [row], holdsList: cold, routes }],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(cold ? 0 : 200);
    if (!cold) {
      expect(screen.queryByText('LIVE')).toBeNull();
      view.holdList();
      await settle(30_000);
    }
    await fleet.emit({
      type: 'session.status',
      session_id: 's1',
      is_live: true,
      is_awaiting_input: false,
      current_turn_id: 'goal-turn',
    });
    // The held response already passed the routes seam and still carries IDLE.
    // A read begun after the start receives the gateway's current LIVE row.
    const url = new URL('http://gateway.example.com/v1/sessions');
    routes['/v1/sessions'] = sessionsWindow(
      [{ ...row, live: true, current_turn_id: 'goal-turn' }],
      url,
    );
    const read = listReads(view.requests);
    if (cold) view.releasePages();
    else view.releaseList();
    await settle();
    expect(screen.getByText('LIVE')).toBeVisible();
    expect(listReads(view.requests)).toBe(read);
    await settle(200);

    routes['/v1/sessions'] = sessionsWindow([row], url);
    await fleet.emit({
      type: 'session.status',
      session_id: 's1',
      is_live: false,
      is_awaiting_input: false,
      current_turn_id: null,
    });
    await settle(200);
    expect(screen.queryByText('LIVE')).toBeNull();
  });

  it('accepts snapshots during continual fleet activity without retrying them', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(200);
    const fetch = globalThis.fetch;
    let reads = 0;
    let announce = true;
    globalThis.fetch = async (input, init) => {
      const response = await fetch(input, init);
      const url = new URL(String(input));
      if (url.pathname === '/v1/sessions' && !url.searchParams.has('root')) {
        reads += 1;
        // Every returning snapshot crosses a newer status. Cap the fixture at three
        // announcements so the former retry loop fails a count rather than hanging.
        if (announce && reads <= 3)
          fleet.dispatch({
            type: 'session.status',
            session_id: 's1',
            is_live: true,
            current_turn_id: `turn-${reads}`,
          });
      }
      return response;
    };
    await settle(30_000);
    expect(screen.getByText('LIVE')).toBeVisible();
    // One extra window read adopts the idle-to-live promotion, not every status.
    expect(reads).toBe(2);

    announce = false;
    await fleet.emit({ type: 'session.status', session_id: 's1', is_live: false });
    await settle(200);
    expect(screen.queryByText('LIVE')).toBeNull();
    expect(reads).toBe(3);
  });

  it('keeps a terminal resync queued behind a slow poll', async () => {
    const fleet = fleetHub();
    const row = listSession({ id: 's1', title: 'First', live: true });
    const routes: Record<string, unknown> = {};
    const view = renderSessionsScreen({
      machines: [{ sessions: [row], routes }],
      subscriptions: fleet.hub as never,
    });
    restore = view.restore;
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    await settle(200);
    view.holdList();
    await settle(30_000);
    const read = listReads(view.requests);
    await fleet.emit({ type: 'session.status', session_id: 's1', is_live: false });
    routes['/v1/sessions'] = sessionsWindow(
      [{ ...row, live: false }],
      new URL('http://gateway.example.com/v1/sessions'),
    );
    await settle(200);
    expect(screen.getByText('LIVE')).toBeVisible();
    view.releaseList();
    await settle();
    expect(screen.queryByText('LIVE')).toBeNull();
    expect(listReads(view.requests)).toBe(read + 1);
  });

  it('slows its safety net while the stream delivers, and speeds back up when it drops', async () => {
    const fleet = fleetHub();
    const view = oneRow(fleet);
    restore = view.restore;
    await settle(200);
    const read = listReads(view.requests);

    // The five-second reachability poll is what the stream replaces.
    await settle(5_000);
    expect(listReads(view.requests)).toBe(read);

    // The net is still there, just slack.
    await settle(25_000);
    expect(listReads(view.requests)).toBe(read + 1);

    // No stream, no slack: a dead gateway must not keep looking alive for half a minute.
    await fleet.streaming(false);
    await settle(5_000);
    expect(listReads(view.requests)).toBe(read + 2);
  });

  // Regression, user report in this Vis session (paraphrased: "on one machine I cannot
  // tell that the other machine has news, and when I switch to it the news is missing"):
  // the fleet stream carries ONE gateway, but its live state slowed the poll of every
  // paired machine to thirty seconds.
  const twoMachines = (fleet: ReturnType<typeof fleetHub>) => {
    const view = renderSessionsScreen({
      machines: [
        { label: 'laptop', sessions: [listSession({ id: 's1', title: 'Here' })] },
        { label: 'studio', sessions: [listSession({ id: 's2', title: 'There' })] },
      ],
      subscriptions: fleet.hub as never,
    });
    fleet.hub.gatewayUrl = view.conns[0]!.url;
    return view;
  };
  const machineReads = (view: ReturnType<typeof twoMachines>, index: number) =>
    listReads(
      view.requests.filter((request) => request.machine === new URL(view.conns[index]!.url).origin),
    );

  it('keeps the five-second poll for a machine that the stream does not carry', async () => {
    const fleet = fleetHub();
    const view = twoMachines(fleet);
    restore = view.restore;
    await settle(200);
    const streamed = machineReads(view, 0);
    view.setRows(1, [
      listSession({ id: 's2', title: 'There', answer_count: 1, is_unread: true, unread_answers: 1 }),
    ]);

    await settle(5_000);
    expect(screen.getByRole('button', { name: /^studio/ })).toHaveTextContent('unread');
    // The streamed machine keeps its slack net.
    expect(machineReads(view, 0)).toBe(streamed);
  });

  it('reads a machine at once when its tab is pressed', async () => {
    const fleet = fleetHub();
    const view = twoMachines(fleet);
    restore = view.restore;
    await settle(200);
    view.setRows(1, [listSession({ id: 's2', title: 'There, answered' })]);

    await act(async () => {
      screen.getByRole('button', { name: /^studio/ }).click();
    });
    await settle(100);
    expect(screen.getByText('There, answered')).toBeVisible();
  });

  it('reads the streamed machine when its frame lands during a partial poll', async () => {
    const fleet = fleetHub();
    const view = twoMachines(fleet);
    restore = view.restore;
    await settle(200);
    const streamed = machineReads(view, 0);
    const other = machineReads(view, 1);
    // The five-second tick starts a partial poll, and the list read stays open.
    view.holdList();
    await settle(5_000);
    // A frame on the stream asks for the window while that poll is still open.
    await fleet.emit({ type: 'stream.ready' } as SseEvent);
    await settle(200);
    view.releaseList();
    await settle(0);
    expect(machineReads(view, 0)).toBe(streamed + 1);
    expect(machineReads(view, 1)).toBe(other + 1);
  });
});
