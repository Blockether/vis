// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { Subagent } from '../lib/types';
import { agentHop, arrowsTaken } from './agent-navigation';
import { agentPath } from './agent-path';
import { TeamView } from './team-view';
import { AgentDock } from './AgentDock';

const base: Subagent = { session_id: 'a1', parent_id: 'lead', leader_id: 'lead', team_id: 'turn-1',
  task: 'Read the logs', role: 'research', status: 'running', iteration_budget: 30, iterations_used: 12 };
// A subagent that asks its leader. The leader answers it; the person never sees the question.
const asking: Subagent = { ...base, session_id: 'a2', task: 'Fix the bug', role: 'implement',
  question: 'Keep the old API?', question_entry_id: 40 };

afterEach(() => { cleanup(); vi.restoreAllMocks(); });

describe('AgentDock', () => {
  const dock = (agents: Subagent[], runningTurnId?: string) =>
    render(<AgentDock agents={agents} sid="lead" runningTurnId={runningTurnId} onOpen={vi.fn()} />);
  const region = () => screen.getByRole('region', { name: 'Subagents of this turn' });
  const rows = () => within(region()).queryAllByRole('button').filter((button) => button.hasAttribute('data-agent-row'));

  it('keeps the live map open and prior nodes in place as agents join', () => {
    const agents = [[], [], ['a1', 'a2'], [], ['a3', 'a4']].map((after, index) => ({
      ...base, after, id: 'a' + (index + 1), session_id: String(index), created_at: index,
    }));
    const live = (members: Subagent[]) => (
      <TeamView.Provider value="mix">
        <AgentDock agents={members} sid="lead" runningTurnId="turn-1" onOpen={vi.fn()} />
      </TeamView.Provider>
    );
    const view = render(live(agents.slice(0, 3)));
    fireEvent.click(screen.getByRole('button', { name: /^Team/ }));
    const button = screen.getByRole('button', { name: 'Dependencies' });
    fireEvent.click(button);
    const positions = () => Array.from(region().querySelectorAll('[data-graph] text'), node =>
      [node.getAttribute('x'), node.getAttribute('y')]);
    const initial = positions();
    view.rerender(live([{ ...agents[0], status: 'completed' }, ...agents.slice(1)]));
    expect(positions().slice(0, 3)).toEqual(initial);
    expect(region().querySelectorAll('[data-link]')).toHaveLength(4);
    expect(region().querySelector('[data-graph] text')).toHaveClass('text-ok-ink');
    expect(button.compareDocumentPosition(screen.getByRole('list')) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
  });

  it('shows nothing for an empty team, or a finished team after its turn', () => {
    expect(dock([]).container).toBeEmptyDOMElement();
    cleanup();
    expect(dock([{ ...base, status: 'completed' }]).container).toBeEmptyDOMElement();
  });

  it('folds the whole team of the running turn to one line: its time', () => {
    dock([{ ...base, status: 'completed', result: 'Found 3 routes' }, { ...asking, title: 'Fix it' }], 'turn-1');
    const line = within(region()).getByRole('button', { expanded: false });
    expect(line).toHaveAccessibleName(/^team( \d+[hms][\d ms]*)?$/);
    expect(rows()).toEqual([]);
    expect(region().querySelectorAll('svg')).toHaveLength(1);
  });

  it('shows the stored clock of its team, and the longest one of several docked teams', () => {
    const clocks = new Map([['turn-1', { turn_id: 'turn-1', worked_ms: 5_000 }], ['turn-0', { turn_id: 'turn-0', worked_ms: 65_000 }]]);
    render(<AgentDock agents={[base, { ...base, session_id: 'old', team_id: 'turn-0' }]} clocks={clocks} sid="lead" runningTurnId="turn-1" onOpen={vi.fn()} />);
    expect(within(region()).getByRole('button', { expanded: false })).toHaveAccessibleName('team 1m 05s');
  });

  it('ticks a running team clock from busy_started_at, not from a stale elapsed_ms', () => {
    vi.spyOn(Date, 'now').mockReturnValue(1_700_000_100_000);
    const clock = { turn_id: 'turn-1', worked_ms: 5_000, busy_started_at: 1_700_000_040_000, elapsed_ms: 5_000 };
    render(<AgentDock agents={[base]} clocks={new Map([['turn-1', clock]])} sid="lead" runningTurnId="turn-1" onOpen={vi.fn()} />);
    expect(within(region()).getByRole('button', { expanded: false })).toHaveAccessibleName('team 1m 05s');
  });

  it('keeps a team after its turn while one of its agents still works, and only that team', () => {
    dock([base, { ...base, session_id: 'old', team_id: 'turn-0', status: 'completed' }], 'turn-2');
    const line = within(region()).getByRole('button', { expanded: false });
    expect(line).toHaveAccessibleName(/^team( \d+[hms][\d ms]*)?$/);
    fireEvent.click(line);
    expect(rows()).toHaveLength(1);
    expect(rows()[0]).toHaveTextContent(/^researchA1Read the logsrunning$/);
  });
});

// User report: a subagent session had two headers. One header shows the session path.
describe('agentPath', () => {
  const lead = { parent_id: 'lead', leader_id: 'lead' };

  it('keeps the way back before the team rows arrive', () => {
    expect(agentPath('a2', lead, [], 'Fix the bug')).toEqual({
      parentId: 'lead', parent: { role: { text: 'leader', ink: 'text-role-leader' } }, self: { label: 'Fix the bug' } });
  });

  it('names a child of the leader with its role and its #N', () => {
    expect(agentPath('a2', lead, [base, asking], 'title')).toEqual({ parentId: 'lead', parent: { role: { text: 'leader', ink: 'text-role-leader' } },
      self: { role: { text: 'implement', ink: 'text-role-implement' }, label: 'A2' } });
  });

  it('names the parent of a grandchild by its role and name', () => {
    const grandchild: Subagent = { ...base, session_id: 'g1', parent_id: 'a1', team_id: 'a1-turn', title: 'Grep logs' };
    expect(agentPath('g1', { parent_id: 'a1', leader_id: 'lead' }, [base, grandchild], 'title')).toEqual({
      parentId: 'a1',
      parent: { role: { text: 'research', ink: 'text-role-research' }, label: 'A1' },
      self: { role: { text: 'research', ink: 'text-role-research' }, label: 'Grep logs' },
    });
  });

  it('gives no path to a leader session', () => {
    expect(agentPath('lead', { leader_id: 'lead' }, [base], 'title')).toBeUndefined();
  });
});

// User request: ← and → move between the leader and its subagents.
describe('agentHop', () => {
  const done: Subagent = { ...base, session_id: 'a3', status: 'completed' };

  it('goes left to the parent and right to the working child, else the newest', () => {
    expect(agentHop('ArrowLeft', 'a1', 'lead', [base])).toBe('lead');
    expect(agentHop('ArrowLeft', 'lead', undefined, [base])).toBeUndefined();
    expect(agentHop('ArrowRight', 'lead', undefined, [base, done])).toBe('a1');
    expect(agentHop('ArrowRight', 'lead', undefined, [{ ...base, status: 'completed' }, done])).toBe('a3');
    expect(agentHop('ArrowRight', 'a1', 'lead', [base])).toBeUndefined();
    expect(agentHop('ArrowUp', 'a1', 'lead', [base])).toBeUndefined();
  });

  it('leaves the arrows to a field with text, a scroller and a menu', () => {
    const empty = document.createElement('textarea');
    const typed = Object.assign(document.createElement('textarea'), { value: 'x' });
    const code = document.createElement('pre');
    const menu = Object.assign(document.createElement('div'), { role: 'menu' });
    menu.setAttribute('role', 'menu');
    const item = menu.appendChild(document.createElement('button'));
    expect(arrowsTaken(empty)).toBe(false);
    expect(arrowsTaken(typed)).toBe(true);
    expect(arrowsTaken(code)).toBe(true);
    expect(arrowsTaken(item)).toBe(true);
    expect(arrowsTaken(document.body)).toBe(false);
  });
});
