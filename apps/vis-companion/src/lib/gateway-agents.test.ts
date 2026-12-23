/** @vitest-environment jsdom */
import { afterEach, describe, expect, it, vi } from 'vitest';
import teamUpdated from '../../../../contract/fixtures/team-updated.json';
import { attachTransport } from './attach-test-fixture';
import { GatewayClient } from './gateway';
import { SessionSubscriptionHub } from './subscriptions';
import type { AgentsAgent } from './wire.generated';
import type { SseEvent } from './types';

afterEach(() => vi.unstubAllGlobals());

describe('Subagent team client', () => {
  it('applies a live team summary to the cached session row', async () => {
    vi.stubGlobal('fetch', vi.fn(async () => new Response(
      JSON.stringify({ id: 'team-row', title: 'Lead' }),
      { headers: { 'Content-Type': 'application/json' } },
    )));
    const client = new GatewayClient({ url: 'http://team-row.example.com' });
    await client.session('team-row');
    expect(client.noteSessionTeam('team-row', { active: 2, total: 3 })?.team).toEqual({ active: 2, total: 3 });
    expect(client.cachedSession('team-row')?.team).toEqual({ active: 2, total: 3 });
    expect(client.noteSessionTeam('team-row', { active: -1, total: 3 })?.team).toEqual({ active: 2, total: 3 });
  });
});

// Contract fixture `team-updated.json`: the Companion must draw the same team as the gateway.
describe('streamed agent rows', () => {
  async function hubWith(remember = vi.fn(), autoAttach = true) {
    const transport = attachTransport({ rememberAgents: remember }, { autoAttach });
    const hub = new SessionSubscriptionHub(transport.client);
    hub.subscribeSession('lead', () => {});
    await vi.waitFor(() => expect(transport.control).toHaveBeenCalledOnce());
    return { hub, emit: (event: Record<string, unknown>) => transport.streams[0].emit({ session_id: 'lead', ...event } as SseEvent) };
  }

  it('merges each session.team_updated into the detail team, and a repeated event changes nothing', async () => {
    const { hub, emit } = await hubWith();
    emit({ type: 'session.detail', attach_id: 1, agents: teamUpdated.base });
    for (const event of teamUpdated.events) emit({ type: 'session.team_updated', ...event });
    expect(hub.team('lead')).toEqual(teamUpdated.merged as unknown as AgentsAgent[]);
    for (const event of teamUpdated.events) emit({ type: 'session.team_updated', ...event });
    expect(hub.team('lead')).toEqual(teamUpdated.merged as unknown as AgentsAgent[]);
    hub.dispose();
  });

  // One changed row is not the team: before the attach frame, a push would hide the other children.
  it('keeps no team from a push before the attach frame', async () => {
    const { hub, emit } = await hubWith(vi.fn(), false);
    emit({ type: 'session.team_updated', ...teamUpdated.events[0] });
    expect(hub.team('lead')).toBeUndefined();
    hub.dispose();
  });

  it('keeps the last team of a session for the next app start, and forgets it with the session', () => {
    const client = new GatewayClient({ url: 'http://team-cache.example.com' });
    client.rememberAgents('lead', teamUpdated.base as unknown as AgentsAgent[]);
    expect(client.cachedAgents('lead')).toEqual(teamUpdated.base);
    client.rememberAgents('lead', []);
    expect(client.cachedAgents('lead')).toBeNull();
    client.rememberAgents('lead', teamUpdated.base as unknown as AgentsAgent[]);
    client.forgetDeletedSession('lead');
    expect(client.cachedAgents('lead')).toBeNull();
  });
});

// User report 2026-12-08: a message queued during a visit was missing when the person came
// back, and showed only after the queue read. Live queue frames must reach the cache.
describe('streamed queue rows', () => {
  it('keeps each live queue row in the cache that the next visit paints first', async () => {
    const client = new GatewayClient({ url: 'http://queue-cache.example.com' });
    const transport = attachTransport({
      rememberQueuedTurn: (sid: string, row: never) => client.rememberQueuedTurn(sid, row),
      forgetQueuedTurn: (sid: string, tid: string) => client.forgetQueuedTurn(sid, tid),
    }, { autoAttach: true });
    const hub = new SessionSubscriptionHub(transport.client);
    hub.subscribeSession('lead', () => {});
    await vi.waitFor(() => expect(transport.control).toHaveBeenCalledOnce());
    const emit = (event: Record<string, unknown>) => transport.streams[0].emit({ session_id: 'lead', ...event } as SseEvent);
    emit({ type: 'session.detail', attach_id: 1, agents: [] });
    emit({ type: 'turn.queued', seq: 5, turn_id: 'first', status: 'queued', request: 'One' });
    emit({ type: 'turn.queued', seq: 6, turn_id: 'second', status: 'queued', request: 'Two' });
    emit({ type: 'turn.queued.updated', seq: 7, turn_id: 'first', status: 'queued', request: 'One, edited' });
    expect(client.cachedQueuedTurns('lead')?.map((row) => [row.turnId, row.request])).toEqual([
      ['first', 'One, edited'], ['second', 'Two'],
    ]);
    emit({ type: 'turn.started', seq: 8, turn_id: 'first' });
    expect(client.cachedQueuedTurns('lead')?.map((row) => row.turnId)).toEqual(['second']);
    hub.dispose();
  });
});
