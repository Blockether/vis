// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from 'vitest';

import { attachTransport } from './attach-test-fixture';
import { GatewayClient } from './gateway';
import { SessionSubscriptionHub } from './subscriptions';
import { draftMessageKey, peekDraftMessage, writeDraftMessage } from './draft-messages';
import type { SseEvent } from './types';

let hub: SessionSubscriptionHub | null = null;
afterEach(() => {
  hub?.dispose();
  hub = null;
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

// Regression: deleting a session in the TUI or another app left this client's
// watched session, cached transcript and composer draft alive.
describe('session deletion across app clients', () => {
  it.each(['session', 'fleet', 'reconnect'] as const)(
    'retires a deletion from the %s stream once',
    async (channel) => {
      const conn = { url: `http://delete-${channel}.example.com` };
      const client = new GatewayClient(conn);
      const rows = [
        { id: 's1', title: 'Deleted' },
        { id: 's2', title: 'Kept' },
      ];
      vi.stubGlobal(
        'fetch',
        vi.fn(
          async (input: string) =>
            new Response(
              JSON.stringify(
                new URL(input).pathname === '/v1/sessions' ? { sessions: rows } : rows[0],
              ),
            ),
        ),
      );
      await client.listSessions();
      await client.session('s1');
      client.rememberRunningTurn('s1', { id: 'turn-1' });
      const draft = draftMessageKey(client.base, 's1');
      writeDraftMessage(draft, { text: 'Unsent message' });
      const transport = attachTransport({}, { autoAttach: true });
      vi.spyOn(client, 'streamAttach').mockImplementation(transport.methods.streamAttach);
      vi.spyOn(client, 'updateAttach').mockImplementation(transport.methods.updateAttach);
      hub = new SessionSubscriptionHub(client);
      const sessionSeen = vi.fn();
      const fleetSeen = vi.fn();
      hub.subscribeSession('s1', sessionSeen);
      hub.subscribeSession('s2', vi.fn());
      hub.subscribeFleet(fleetSeen);
      await vi.waitFor(() => expect(transport.control).toHaveBeenCalledOnce());
      const stream = transport.streams[0];
      stream.emit({ type: 'turn.started', session_id: 's1', turn_id: 'turn-1', seq: 4 });
      sessionSeen.mockClear();
      fleetSeen.mockClear();
      const deleted: SseEvent = {
        type: 'session.deleted',
        session_id: 's1',
        seq: 5,
        ...(channel === 'fleet' ? { scope: 'fleet' } : {}),
      };
      if (channel === 'reconnect') {
        stream.lose();
        stream.open();
        await vi.waitFor(() => expect(transport.control).toHaveBeenCalledTimes(2));
        expect(transport.control.mock.calls[1][1].attach).toContainEqual({ session_id: 's1', attach_id: 2, after: 4, epoch: 'epoch-1' });
        fleetSeen.mockClear();
        sessionSeen.mockClear();
      }
      stream.emit(deleted);
      stream.emit({ type: 'session.deleted', session_id: 's1', seq: 5 });
      stream.emit({ type: 'turn.started', session_id: 's1', turn_id: 'late', seq: 6 });

      expect(sessionSeen.mock.calls).toEqual([[deleted]]);
      expect(fleetSeen.mock.calls).toEqual([[deleted]]);
      expect(client.cachedSession('s1')).toBeNull();
      expect(client.cachedRunningTurn('s1')).toBeNull();
      expect(client.cachedSessions()?.map((row) => row.id)).toEqual(['s2']);
      expect(peekDraftMessage(draft).text).toBe('');
      // A stale list or project-page response from another client instance cannot
      // overwrite the deletion shared with this gateway's snapshots.
      const other = new GatewayClient(conn);
      expect((await other.listSessions()).map((row) => row.id)).toEqual(['s2']);
      const page = await other.listProjectPage('/project', 10, '', new Map());
      expect(page.rows.map((row) => row.id)).toEqual(['s2']);
      expect(page.total).toBe(1);
      const reopened = vi.fn();
      const opened = transport.streams.length;
      hub.subscribeSession('s1', reopened);
      expect(reopened).toHaveBeenCalledWith(
        expect.objectContaining({ type: 'session.deleted' }),
      );
      expect(reopened).toHaveBeenCalledTimes(1);
      expect(transport.streams).toHaveLength(opened);
    },
  );
  it('keeps the same live fleet feed after the last session is deleted', async () => {
    const t = attachTransport({}, { autoAttach: true });
    hub = new SessionSubscriptionHub(t.client);
    const states: boolean[] = [];
    hub.subscribeFleetState((live) => states.push(live));
    hub.subscribeSession('s1', vi.fn());
    hub.subscribeFleet(vi.fn());
    await vi.waitFor(() => expect(t.control).toHaveBeenCalledOnce());
    t.streams[0].emit({ type: 'session.deleted', scope: 'fleet', session_id: 's1', seq: 1 });
    expect(t.streams).toHaveLength(1);
    expect(states).toEqual([false, true]);
  });
});
