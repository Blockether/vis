/** @vitest-environment jsdom */
import { afterEach, describe, expect, it, vi } from 'vitest';
import teamUpdated from '../../../../packages/vis-contract/resources/vis-contract/fixtures/team-updated.json';
import { attachTransport } from './attach-test-fixture';
import { GatewayClient } from './gateway';
import { SessionSubscriptionHub } from './subscriptions';
import type { SseEvent, Subagent } from './types';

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
    expect(hub.team('lead')).toEqual(teamUpdated.merged as unknown as Subagent[]);
    for (const event of teamUpdated.events) emit({ type: 'session.team_updated', ...event });
    expect(hub.team('lead')).toEqual(teamUpdated.merged as unknown as Subagent[]);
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
    client.rememberAgents('lead', teamUpdated.base as unknown as Subagent[]);
    expect(client.cachedAgents('lead')).toEqual(teamUpdated.base);
    client.rememberAgents('lead', []);
    expect(client.cachedAgents('lead')).toBeNull();
    client.rememberAgents('lead', teamUpdated.base as unknown as Subagent[]);
    client.forgetDeletedSession('lead');
    expect(client.cachedAgents('lead')).toBeNull();
  });
});
