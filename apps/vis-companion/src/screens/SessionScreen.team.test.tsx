// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { fireEvent, screen, within } from '@testing-library/react';

import type { Subagent } from '../lib/types';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';

const NOW = Date.now();

function child(session: string, change: Partial<Subagent> = {}): Subagent {
  return {
    session_id: 'child', parent_id: session, leader_id: session, team_id: 'turn-with-team',
    title: 'Contract review', task: 'Review the contract', status: 'completed',
    iteration_budget: 4, created_at: NOW - 50_000, finished_at: NOW - 40_000, ...change,
  } as Subagent;
}

function turn(agents: Subagent[]) {
  return {
    turn_id: 'turn-with-team',
    request: 'review the contract',
    status: 'completed',
    created_at: NOW - 60_000,
    iterations: [{ position: 0, answer: 'Both reviews pass.' }],
    agents,
  };
}

// User report 2026-11-05: on open, the team block of a turn came after the rest of the
// transcript. The block waited for a second read of the team; the transcript turn holds it.
describe('the team of a stored turn', () => {
  it('paints with its turn', async () => {
    const session = sessionFixture({ team: { active: 0, total: 1 } });
    renderSessionScreen({
      session,
      client: { transcript: () => Promise.resolve([turn([child(session.id)])]) },
    });
    expect(await screen.findByText('review the contract')).toBeInTheDocument();
    const team = screen.getByRole('region', { name: 'Subagents' });
    fireEvent.click(within(team).getByRole('button', { name: /^team/, expanded: false }));
    expect(within(team).getAllByText('Contract review').length).toBeGreaterThan(0);
  });

  // A row that this device cached on an earlier visit is older than the transcript row. The
  // cached RUNNING row put the team in the dock, out of its turn, until the stream sent the team.
  it('keeps the transcript row over an older cached row', async () => {
    const session = sessionFixture({ team: { active: 0, total: 2 } });
    const running = child(session.id, { status: 'running', finished_at: undefined });
    renderSessionScreen({
      session,
      client: {
        transcript: () => Promise.resolve([turn([child(session.id)])]),
        cachedAgents: () => [running, child(session.id, { session_id: 'other', title: 'Docs review' })],
      },
    });
    expect(await screen.findByText('review the contract')).toBeInTheDocument();
    const team = screen.getByRole('region', { name: 'Subagents' });
    fireEvent.click(within(team).getByRole('button', { name: /^team/, expanded: false }));
    expect(within(team).getAllByText('Contract review').length).toBeGreaterThan(0);
    expect(within(team).queryByText(/running/i)).not.toBeInTheDocument();
  });
});

// User report 2026-11-17: a subagent that waited for an earlier task showed the new-session cue
// ("What would you like to work on?") and did not say which task it waited for.
describe('a subagent that did not start', () => {
  it('names the task it waits for at the foot of its transcript', async () => {
    const session = sessionFixture({ agent: { role: 'subagent', parent_id: 'lead', leader_id: 'lead' } });
    const self = child('lead', { session_id: session.id, id: 'a8', status: 'waiting', after: ['a7'], finished_at: undefined });
    const earlier = child('lead', { session_id: 'implementer', id: 'a7', status: 'running', finished_at: undefined });
    renderSessionScreen({
      session,
      client: { transcript: () => Promise.resolve([]), cachedAgents: () => [earlier, self] },
    });
    expect(await screen.findByText('waiting for a7')).toBeInTheDocument();
    expect(screen.queryByText('What would you like to work on?')).not.toBeInTheDocument();
  });
});

// User report 2026-12-02: the footer of a subagent session listed the Bash tasks of the subagent.
describe('the background chip', () => {
  const rows = [
    { id: 't1', session_id: 's1', name: 't1 shell', label: 'npx vitest run', kind: 'shell', state: 'running', view_ids: [], detached: true },
  ];
  const chip = { name: /background task/ };

  it('lists the Tasks of a leader session', async () => {
    const session = sessionFixture();
    renderSessionScreen({ session, subscriptions: { tasks: () => rows } });
    expect(await screen.findByRole('button', chip)).toBeInTheDocument();
  });

  it('does not show in a subagent session', async () => {
    const session = sessionFixture({ agent: { role: 'subagent', parent_id: 'lead', leader_id: 'lead' } });
    renderSessionScreen({ session, subscriptions: { tasks: () => rows } });
    await new Promise((resolve) => setTimeout(resolve, 50));
    expect(screen.queryByRole('button', chip)).not.toBeInTheDocument();
  });
});
