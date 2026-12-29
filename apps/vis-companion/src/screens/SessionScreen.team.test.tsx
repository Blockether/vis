// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { fireEvent, screen, within } from '@testing-library/react';

import type { AgentsAgent } from '../lib/wire.generated';
import { renderSessionScreen, sessionFixture, turnRow } from './session-screen-harness';
import { sessionAgent } from '../test-wire';

const NOW = Date.now();

function child(session: string, change: Partial<AgentsAgent> = {}): AgentsAgent {
  return {
    session_id: 'child', parent_id: session, leader_id: session, team_id: 'turn-with-team',
    title: 'Contract review', task: 'Review the contract', status: 'completed',
    created_at: NOW - 50_000, finished_at: NOW - 40_000, ...change,
  } as AgentsAgent;
}

function turn(agents: AgentsAgent[]) {
  return turnRow({
    turn_id: 'turn-with-team',
    request: 'review the contract',
    created_at: NOW - 60_000,
    content: [{ id: 'answer', type: 'prose', markdown: 'Both reviews pass.' }],
    agents,
  });
}

// User report 2026-11-05: on open, the team block of a turn came after the rest of the
// transcript. The block waited for a second read of the team; the transcript turn holds it.
describe('the team of a stored turn', () => {
  it('keeps the team count and shows stages above the agent rows before the final answer', async () => {
    const session = sessionFixture({ team: { active: 0, total: 5 } });
    const agents = [[], [], ['a1', 'a2'], [], ['a3', 'a4']].map((after, index) =>
      child(session.id, { id: 'a' + (index + 1), session_id: 'child-' + index, after }));
    renderSessionScreen({ session, client: { transcript: () => Promise.resolve([turn(agents)]) } });
    const team = await screen.findByRole('region', { name: 'Subagents' });
    const toggle = within(team).getByRole('button', { name: /^Team/, expanded: false });
    expect(team.compareDocumentPosition(screen.getByText('Both reviews pass.')) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    expect(toggle).toHaveAccessibleName(/^Team.*5/);
    const graph = within(team).getByRole('button', { name: 'Graph', expanded: false });
    expect(graph.closest('[data-team-line]')).toBe(toggle.closest('[data-team-line]'));
    expect(graph).toHaveTextContent(/^Graph$/);
    expect(graph.querySelector('svg')).toBeTruthy();
    expect(graph).toHaveAttribute('data-disclosure-toggle');
    expect(within(team).queryByRole('group', { name: 'Team stages' })).toBeNull();
    fireEvent.click(graph);
    expect(within(team).getByRole('button', { name: /A3, .*after A1, A2/ })).toBeVisible();
    expect(within(team).queryByRole('button', { name: 'Timeline' })).toBeNull();
    fireEvent.click(graph);
    expect(toggle).toHaveAttribute('aria-expanded', 'true');
    expect(graph).toHaveAttribute('aria-expanded', 'false');
    fireEvent.click(graph);
    fireEvent.click(toggle);
    fireEvent.click(toggle);
    expect(toggle).toHaveAccessibleName(/^Team.*5/);
    expect(graph).toHaveAttribute('aria-expanded', 'false');
    expect(within(team).queryByRole('group', { name: 'Team stages' })).toBeNull();
    fireEvent.click(graph);
    expect(within(team).getByRole('button', { name: /A5, .*after A3, A4/ })).toBeVisible();
  });

  it('paints with its turn', async () => {
    const session = sessionFixture({ team: { active: 0, total: 1 } });
    renderSessionScreen({
      session,
      client: { transcript: () => Promise.resolve([turn([child(session.id)])]) },
    });
    expect(await screen.findByText('review the contract')).toBeInTheDocument();
    const team = screen.getByRole('region', { name: 'Subagents' });
    fireEvent.click(within(team).getByRole('button', { name: /^team/i, expanded: false }));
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
    fireEvent.click(within(team).getByRole('button', { name: /^team/i, expanded: false }));
    expect(within(team).getAllByText('Contract review').length).toBeGreaterThan(0);
    expect(within(team).queryByText(/running/i)).not.toBeInTheDocument();
  });
});

// User report 2026-11-17: a subagent that waited for an earlier task showed the new-session cue
// ("What's next?") and did not say which task it waited for.
describe('a subagent that did not start', () => {
  it('names the task it waits for at the foot of its transcript', async () => {
    const session = sessionFixture({ agent: sessionAgent({ role: 'subagent', parent_id: 'lead', leader_id: 'lead' }) });
    const self = child('lead', { session_id: session.id, id: 'a8', status: 'waiting', after: ['a7'], finished_at: undefined });
    const earlier = child('lead', { session_id: 'implementer', id: 'a7', status: 'running', finished_at: undefined });
    renderSessionScreen({
      session,
      client: { transcript: () => Promise.resolve([]), cachedAgents: () => [earlier, self] },
    });
    expect(await screen.findByText('waiting for a7')).toBeInTheDocument();
    expect(screen.queryByText(/What's next/)).not.toBeInTheDocument();
  });
});

// User report 2026-12-02: the footer of a subagent session listed the Bash tasks of the subagent.
describe('the Tasks tab', () => {
  const rows = [
    { id: 't1', session_id: 's1', name: 't1 shell', label: 'npx vitest run', kind: 'shell', state: 'running', origin: {},
      started_at: 0, view_ids: [], detached: true },
  ];
  const processes = { name: 'Tasks' };

  it('lists the Tasks of a leader session', async () => {
    const session = sessionFixture();
    renderSessionScreen({ session, subscriptions: { tasks: () => rows } });
    fireEvent.click(await screen.findByRole('button', { name: 'Right sidebar' }));
    const tab = await screen.findByRole('tab', processes);
    expect(tab.querySelector('svg.lucide-activity')).toBeInTheDocument();
    fireEvent.click(tab);
    expect(screen.getByRole('tabpanel', processes)).toHaveTextContent('npx vitest run');
    expect(screen.queryByText(/in background/i)).toBeNull();
  });

  it('does not show in a subagent session', async () => {
    const session = sessionFixture({ agent: sessionAgent({ role: 'subagent', parent_id: 'lead', leader_id: 'lead' }) });
    renderSessionScreen({ session, subscriptions: { tasks: () => rows } });
    fireEvent.click(await screen.findByRole('button', { name: 'Right sidebar' }));
    expect(screen.queryByRole('tab', processes)).not.toBeInTheDocument();
  });
});
