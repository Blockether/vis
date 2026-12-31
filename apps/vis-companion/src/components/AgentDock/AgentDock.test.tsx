// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { AgentsAgent } from '@/lib/wire.generated';
import { agentHop, arrowsTaken } from '@/scenes/Session/agent-navigation';
import { TeamArrows, TeamView } from '@/components/AgentTeam/team-view';
import { AgentDock, TeamPhase } from './AgentDock';
import { TurnPhaseLine } from '@/scenes/ChatContent/ChatContent';

const base: AgentsAgent = { session_id: 'a1', parent_id: 'lead', leader_id: 'lead', team_id: 'turn-1',
  task: 'Read the logs', title: 'Read logs', role: 'research', status: 'running', iterations_used: 12 };
// A subagent that asks its leader. The leader answers it; the person never sees the question.
const asking: AgentsAgent = { ...base, session_id: 'a2', task: 'Fix the bug', role: 'implement',
  question: 'Keep the old API?', question_entry_id: 40 };

afterEach(() => { cleanup(); vi.restoreAllMocks(); });

describe('AgentDock', () => {
  const dock = (agents: AgentsAgent[], runningTurnId?: string) =>
    render(<AgentDock agents={agents} sid="lead" runningTurnId={runningTurnId} onOpen={vi.fn()} />);
  const region = () => screen.getByRole('region', { name: 'Subagents of this turn' });
  const rows = () => within(region()).queryAllByRole('button').filter((button) => button.hasAttribute('data-agent-row'));

  it('keeps the phase and its own clock above the team when folded or open', () => {
    const now = 1_700_000_100_000;
    vi.spyOn(Date, 'now').mockReturnValue(now);
    const view = (agents: AgentsAgent[]) => (
      <TeamView.Provider value="mix">
        <AgentDock agents={agents} sid="lead" runningTurnId="turn-1" onOpen={vi.fn()}
          renderPhase={joined => joined
            ? <TeamPhase phase="Vis is running python code" startedAt={now - 125000}
                busy={{ receivedAt: now, busyMs: 3000 }} />
            : <span>Standalone phase</span>} />
      </TeamView.Provider>
    );
    const tree = render(view([]));
    expect(screen.getByText('Standalone phase')).toBeVisible();
    tree.rerender(view([base]));
    const header = region().previousElementSibling as HTMLElement;
    expect(header).toHaveAttribute('data-live-phase');
    expect(within(header).getByRole('status')).toHaveTextContent('Vis is running python code');
    expect(header.querySelector('time')).toHaveTextContent('2m 05s');
    expect(header).toHaveTextContent('No tool call for');
    fireEvent.click(within(region()).getByRole('button', { name: /^Team/ }));
    expect(region().previousElementSibling).toBe(header);
    tree.rerender(view([]));
    expect(screen.getByText('Standalone phase')).toBeVisible();
  });

  it('updates dependencies in place as a live agent finishes', () => {
    const live = (first: AgentsAgent) => (
      <TeamView.Provider value="mix">
        <AgentDock agents={[first, { ...asking, id: 'a2', after: ['a1'] }]}
          sid="lead" runningTurnId="turn-1" onOpen={vi.fn()} />
      </TeamView.Provider>
    );
    const first = { ...base, id: 'a1', title: 'Review' };
    const view = render(live(first));
    expect(region().className).not.toContain('shadow');
    fireEvent.click(screen.getByRole('button', { name: /^Team/ }));
    fireEvent.click(screen.getByRole('button', { name: 'Graph', expanded: false }));
    const map = screen.getByRole('group', { name: 'Team stages' });
    const key = within(map).getByRole('button', { name: 'A1, running' });
    expect(key).toHaveClass('text-accent-ink');
    view.rerender(live({ ...first, status: 'completed' }));
    expect(key).toHaveAccessibleName('A1, done');
    expect(key).toHaveClass('text-ok-ink');
    view.rerender(live({ ...first, status: 'failed' }));
    expect(key).toHaveAccessibleName('A1, failed');
    expect(key).toHaveClass('text-err-ink');
  });

  it('keeps the live map open and prior nodes in place as agents join', () => {
    const agents = [[], [], ['a1', 'a2'], [], ['a3', 'a4']].map((after, index) => ({
      ...base, after, id: 'a' + (index + 1), session_id: String(index), created_at: index,
    }));
    const live = (members: AgentsAgent[]) => (
      <TeamView.Provider value="mix">
        <TeamArrows.Provider value="horizontal">
          <AgentDock agents={members} sid="lead" runningTurnId="turn-1" onOpen={vi.fn()} />
        </TeamArrows.Provider>
      </TeamView.Provider>
    );
    const view = render(live(agents.slice(0, 3)));
    fireEvent.click(screen.getByRole('button', { name: /^Team/ }));
    const button = screen.getByRole('button', { name: 'Graph' });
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
    expect(rows()[0]).toHaveTextContent(/^researchRead logsRead the logsrunning$/);
  });
});

// User report: the text did not match the "Vis" label, and no spinner belongs on the line.
describe('phase line', () => {
  it.each([
    ['standalone', <TurnPhaseLine phase="Vis is working" />],
    ['joined to the team', <TeamPhase phase="Vis is working" />],
  ])('shimmers the %s line without a spinner and types it like the turn labels', (_, line) => {
    const { container } = render(line);
    expect(container.querySelector('svg')).toBeNull();
    const text = screen.getByText('Vis is working...');
    expect(text).toHaveClass('shimmer-text');
    expect(text.closest('.face-app')).toHaveClass('type-turn-meta', 'emphasis-regular', 'slant-aside');
  });
});

// User request: "Vis is working", "Queued" and "Team" share one font.
it('types the team label like the phase line', () => {
  render(<TeamView.Provider value="mix"><AgentDock agents={[base]} sid="lead" runningTurnId="turn-1" onOpen={vi.fn()} /></TeamView.Provider>);
  expect(screen.getByText('Team')).toHaveClass('face-app', 'type-turn-meta', 'emphasis-regular', 'slant-aside');
});

// User report: the cancelled line sat further from the digest than prose does.
it('keeps the cancelled line as close to the trace as prose', () => {
  const { container } = render(<TurnPhaseLine phase="Cancelled by user." terminal />);
  expect(container.firstElementChild).toHaveClass('mt-(--layout-xs)');
  expect(container.firstElementChild).not.toHaveClass('mt-(--layout-xl)');
});

// User report: the time stuck to the phase text, without the clock icon.
describe('phase line clock', () => {
  it.each([
    ['standalone', (startedAt: number) => <TurnPhaseLine phase="Vis is working" startedAt={startedAt} />],
    ['joined to the team', (startedAt: number) => <TeamPhase phase="Vis is working" startedAt={startedAt} />],
  ])('puts the %s time at the right end, after a clock icon', (_, line) => {
    const now = 1_700_000_300_000;
    vi.spyOn(Date, 'now').mockReturnValue(now);
    const { container } = render(line(now - 258_000));
    const time = container.querySelector('time')!;
    expect(time).toHaveTextContent(/^4m 18s$/);
    expect(time).toHaveClass('ml-auto', 'shrink-0');
    expect(time.querySelector('svg')).toBeInTheDocument();
    expect(screen.getByText('Vis is working...')).not.toContainElement(time);
  });
});

// User request: the iteration stands at the right end as I25, with a line before the time.
describe('phase line iteration', () => {
  it.each([
    ['standalone', <TurnPhaseLine phase="Vis is working" iteration={25} startedAt={0} />],
    ['joined to the team', <TeamPhase phase="Vis is working" iteration={25} startedAt={0} />],
  ])('puts I25 and a divider before the %s time', (_, line) => {
    const { container } = render(line);
    const time = container.querySelector('time')!;
    expect(time.previousElementSibling).toHaveTextContent(/^I25$/);
    expect(time.previousElementSibling).toHaveClass('ml-auto', 'shrink-0');
    expect(time).toHaveClass('shrink-0');
    expect(time.firstElementChild).toHaveAttribute('data-slot', 'separator');
    expect(screen.getByText('Vis is working...')).not.toHaveTextContent('I25');
  });
});

// User request: ← and → move between the leader and its subagents.
describe('agentHop', () => {
  const done: AgentsAgent = { ...base, session_id: 'a3', status: 'completed' };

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
