// @vitest-environment jsdom
import { attachTransport } from '../lib/attach-test-fixture';
import { act, cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import type { ReactElement } from 'react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { GatewayClient } from '../lib/gateway';
import teamFixture from '../../../../contract/fixtures/team-updated.json';
import { SessionEventsContext } from '../lib/session-events';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import type { AgentsAgent } from '../lib/wire.generated';
import type { SseEvent, HeldTurn, HeldBlock } from '../lib/types';
import { AgentDock } from './AgentDock';
import { stageGraph, stageLayout } from './team-stages';
import { TeamArrows, TeamView as TeamViewContext } from './team-view';
import { TurnAgents } from './AgentTeam';
import {
  agentLabel,
  agentStatus,
  agentTime,
  agentBars,
  agentUpdate,
  agentsByTurn,
  leaderLane,
  leaderParts,
  storedAgents,
  storedLeaderLane,
  axisMarks,
  dockTeams,
  formatAgentTime,
  teamClockTime,
  useAgentTeam,
} from './agent-team';
import { storySteps, storyTrace } from '../dev/story-steps';

const T0 = new Date(2026, 4, 3, 14, 3, 7).getTime();

function waitActivity(operation: string, duration_ms?: number): NonNullable<HeldBlock['activity']> {
  return {
    state: duration_ms === undefined ? 'running' : 'succeeded',
    counts: { running: duration_ms === undefined ? 1 : 0, succeeded: duration_ms === undefined ? 0 : 1, failed: 0, cancelled: 0 },
    rows: [{ id: 'wait', sequence: 0, operation, presenter: 'generic', signal: 'generic',
      summary: '', state: duration_ms === undefined ? 'running' : 'succeeded', duration_ms, resources: [], evidence: [] }],
  };
}
const child: AgentsAgent = { session_id: 'child', parent_id: 'leader', leader_id: 'leader', team_id: 'turn-1',
  task: 'Verify the contract', status: 'running', iterations_used: 2,
  provider: 'p', model: 'small', created_at: T0 };
const props = { onOpen: vi.fn() };

// The transcript folds a team to its line (user decision), so a test of its table opens it first.
const renderOpen = (ui: ReactElement) => {
  const view = render(ui);
  for (const fold of screen.queryAllByRole('button', { expanded: false })) {
    if (fold.getAttribute('aria-label') !== 'Graph') fireEvent.click(fold);
  }
  return view;
};

const rowTexts = () => screen.getAllByRole('button').filter((row) => row.hasAttribute('data-agent-row')).map((row) => row.textContent);

afterEach(() => { cleanup(); vi.useRealTimers(); vi.restoreAllMocks(); vi.unstubAllGlobals(); });

it('folds a running agent note like a finished reply', () => {
  const agent = { ...child, id: 'a1', title: 'Review', note: 'Checking routes' };
  renderOpen(<TeamViewContext.Provider value="mix">
    <TurnAgents {...props} agents={[agent]} />
  </TeamViewContext.Provider>);
  expect(screen.queryByText('Checking routes')).toBeNull();
  const toggle = screen.getByRole('button', { name: /Review/, expanded: false });
  fireEvent.click(toggle);
  expect(screen.getByText('Checking routes')).toBeVisible();
  fireEvent.click(toggle);
  expect(screen.queryByText('Checking routes')).toBeNull();
  expect(screen.getByRole('list').parentElement).toHaveClass('py-(--layout-sm)');
});

// User report: the open team was narrower than its own header and smaller than the queue.
it('gives docked rows the edges and text size of the team header', () => {
  const { container } = renderOpen(<TeamViewContext.Provider value="mix">
    <AgentDock {...props} agents={[{ ...child, id: 'a1', title: 'Review' }]} sid="leader" runningTurnId="turn-1" />
  </TeamViewContext.Provider>);
  expect(container.querySelector('[data-agent-dock]')!.className).not.toMatch(/(^| )px-/);
  expect(container.querySelector('[data-team-line]')).toHaveClass('edge-inner');
  const row = screen.getByRole('button', { name: /Review/ }).closest('li')!;
  expect(row).toHaveClass('edge-inner');
  expect(row).not.toHaveClass('px-(--layout-md)');
  expect(row.parentElement).toHaveClass('type-trace-copy');
  expect(row.querySelector('.type-trace-detail')).toBeNull();
});

it('previews a finished reply without opening its session and skips empty results', () => {
  const onOpen = vi.fn();
  const agent = { ...child, id: 'a1', title: 'Review', role: 'research' as const, status: 'completed' as const, result: 'Checks **passed**.' };
  renderOpen(<TeamViewContext.Provider value="mix">
    <TurnAgents agents={[agent, { ...child, id: 'a2', session_id: 'second' }]} onOpen={onOpen} />
  </TeamViewContext.Provider>);
  const toggle = screen.getByRole('button', { name: /A1\s*research\s*Review/ });
  const icon = within(toggle).getByRole('img', { name: 'research' });
  expect(icon).toHaveClass('text-role-research');
  expect(icon.previousElementSibling).toHaveClass('border-l', 'border-field-edge');
  expect(icon.nextElementSibling).toHaveTextContent('Review');
  expect(icon.closest('[data-slot="tooltip-trigger"], [title]')).toBeNull();
  expect(toggle.closest('li')).toHaveClass('px-(--layout-md)');
  expect(toggle.closest('.pl-\\(--layout-indent\\)')).not.toBeNull();
  expect(toggle).toHaveAttribute('aria-expanded', 'false');
  expect(screen.queryByText('passed')).toBeNull();
  fireEvent.click(toggle);
  expect(screen.getByText('passed')).toBeVisible();
  expect(screen.getByText('passed').closest('.row-start-2')).toHaveClass('px-(--layout-xl)');
  expect(screen.getByText('passed').closest('p')).toHaveClass('type-trace-detail', 'text-justify');
  expect(onOpen).not.toHaveBeenCalled();
  fireEvent.click(toggle);
  expect(screen.queryByText('passed')).toBeNull();
  const jump = screen.getByRole('button', { name: 'Open session for A1' });
  expect(jump.previousElementSibling).toHaveAttribute('role', 'separator');
  fireEvent.click(jump);
  expect(onOpen).toHaveBeenCalledWith('child');
});

it('links a stage to its row and all prerequisites on hover, click and focus', () => {
  const agents = [[], [], ['a3', 'a4'], [], ['a5', 'a6']].map((after, i) => ({
    ...child, session_id: String(i), id: 'a' + (i + 3), after, created_at: T0 + i,
  }));
  const { container } = renderOpen(<TeamViewContext.Provider value="mix">
    <TurnAgents {...props} agents={agents} />
  </TeamViewContext.Provider>);
  fireEvent.click(screen.getByRole('button', { name: 'Graph', expanded: false }));
  const map = screen.getByRole('group', { name: 'Team stages' });
  expect(map.querySelectorAll('[data-stage-edge]')).toHaveLength(4);
  expect(screen.queryByRole('button', { name: /Dependencies for/ })).toBeNull();
  const node = within(map).getByRole('button', { name: /A5, .*after A3, A4/ });
  const marked = () => [...container.querySelectorAll('li[data-highlight]')].map(el => el.getAttribute('data-highlight'));
  fireEvent.pointerEnter(node, { pointerType: 'mouse' });
  expect(marked()).toEqual(['source', 'source', 'target']);
  fireEvent.pointerLeave(node);
  expect(marked()).toEqual([]);
  const last = within(map).getByRole('button', { name: /A7, .*after A5, A6/ });
  const chain = ['source', 'source', 'source', 'source', 'target'];
  fireEvent.pointerEnter(last, { pointerType: 'mouse' });
  expect(map.querySelectorAll('[data-stage-edge=direct]')).toHaveLength(2);
  expect(map.querySelectorAll('[data-stage-edge=indirect]')).toHaveLength(2);
  expect(marked()).toEqual(chain);
  fireEvent.pointerLeave(last);
  expect(marked()).toEqual([]);
  fireEvent.click(last);
  expect(marked()).toEqual(chain);
  fireEvent.keyDown(last, { key: 'Escape' });
  expect(marked()).toEqual([]);
  const row = container.querySelector('[data-agent-row="4"]')!.closest('li')!;
  fireEvent.pointerEnter(row, { pointerType: 'mouse' });
  expect(marked()).toEqual(chain);
  expect(last).toHaveClass('underline');
  expect(map.querySelectorAll('[data-stage-edge=direct]')).toHaveLength(2);
  expect(map.querySelectorAll('[data-stage-edge=indirect]')).toHaveLength(2);
  fireEvent.pointerLeave(row);
  expect(marked()).toEqual([]);
  expect(last).not.toHaveClass('underline');
  fireEvent.pointerEnter(row, { pointerType: 'touch' });
  expect(marked()).toEqual([]);
  fireEvent.focus(last);
  expect(marked()).toEqual(chain);
  fireEvent.blur(last);
  expect(marked()).toEqual([]);
});

it('places a late independent input beside the other input to the final stage', () => {
  const agents = [[], [], ['a3', 'a4'], [], ['a5', 'a6']].map((after, i) => ({
    ...child, session_id: String(i), id: 'a' + (i + 3), after, created_at: T0 + i,
  }));
  const graph = stageGraph(agents);
  expect(graph.levels.map(level => level.map(node => node.label))).toEqual([['A3', 'A4'], ['A5', 'A6'], ['A7']]);
});

it('keeps agents without dependencies in the first stage', () => {
  const agents = [[], [], [], [], ['a5', 'a6']].map((after, i) => ({
    ...child, session_id: String(i), id: 'a' + (i + 3), after, created_at: T0 + i,
  }));
  const graph = stageGraph(agents);
  expect(graph.levels.map(level => level.map(node => node.label))).toEqual([['A3', 'A4', 'A5', 'A6'], ['A7']]);
});

it('keeps aligned links straight and rounds only the ends of diagonal links', () => {
  const agents = [[], [], ['a1'], ['a1', 'a2']].map((after, i) => ({
    ...child, session_id: String(i), id: 'a' + (i + 1), after,
  }));
  const graph = stageGraph(agents);
  const { path } = stageLayout(graph, 640);
  const [[top, bottom], [, target]] = graph.levels;
  expect(path(bottom, target, 1)).not.toMatch(/[CQ]/);
  expect(path(top, target, 0)).toMatch(/Q.*L.*Q/);
});

it('draws shared inputs once across five stages', () => {
  const inputs = [[], [], [], [], [1, 2], [2, 3], [3, 4], [5, 6], [6, 7], [8], [8, 9], [10, 11]];
  const agents = inputs.map((after, i) => ({
    ...child, session_id: String(i), id: 'a' + (i + 1), after: after.map(k => 'a' + k), created_at: T0 + i,
  }));
  renderOpen(<TeamViewContext.Provider value="mix">
    <TurnAgents {...props} agents={agents} />
  </TeamViewContext.Provider>);
  fireEvent.click(screen.getByRole('button', { name: 'Graph', expanded: false }));
  const map = screen.getByRole('group', { name: 'Team stages' });
  expect(within(map).getAllByRole('button')).toHaveLength(12);
  const graph = stageGraph(agents);
  expect(graph.levels.map(level => level.length)).toEqual([4, 3, 2, 2, 1]);
  const phone = stageLayout(graph, 300);
  expect(phone.width).toBeLessThanOrEqual(300);
  expect(phone.height).toBeGreaterThan(phone.width);
  for (const node of graph.levels.flat()) {
    expect(node.inputs.map(input => input.label)).toEqual(node.agent?.after?.map(id => id.toUpperCase()));
  }
  expect(map.querySelectorAll('[data-stage-edge]')).toHaveLength(15);
  fireEvent.click(within(map).getByRole('button', { name: /^A5,/ }));
  expect(map.querySelectorAll('[data-stage-edge=direct]')).toHaveLength(2);
  expect(map.querySelectorAll('[data-stage-edge=indirect]')).toHaveLength(0);
  fireEvent.click(within(map).getByRole('button', { name: /^A12,/ }));
  expect(map.querySelectorAll('[data-stage-edge=indirect]')).toHaveLength(13);
});

it('points from each dependent agent to its prerequisites', () => {
  const agents = [[], [], ['a1', 'a2'], [], ['a3', 'a4']].map((after, index) => ({
    ...child, session_id: String(index), id: 'a' + (index + 1), after, created_at: T0 + index,
  }));
  const { container } = renderOpen(
    <TeamViewContext.Provider value="mix">
      <TeamArrows.Provider value="horizontal"><TurnAgents {...props} agents={agents} /></TeamArrows.Provider>
    </TeamViewContext.Provider>
  );
  expect(container.querySelector('[data-edge]')).toBeNull();
  expect(container.querySelector('[data-graph]')).toBeNull();
  expect(container.querySelector('[data-count-pair]')).toHaveTextContent('5');
  fireEvent.click(screen.getByRole('button', { name: 'Graph' }));
  const edges = Array.from(container.querySelectorAll('[data-link]'));
  expect(edges.map(edge => edge.getAttribute('data-link'))).toEqual(['2-0', '2-1', '4-2', '4-3']);
  const x = (id: string) => Number(screen.getByText(id, { selector: 'text' }).getAttribute('x'));
  expect(x('A1')).toBeLessThan(x('A3'));
  expect(x('A3')).toBeLessThan(x('A5'));
  expect(x('A4')).toBeLessThan(x('A5'));
  expect(screen.getByRole('region', { name: 'Subagents' })).toHaveClass('mb-(--layout-xs)');
});

it('holds the team header at the end of the transcript and separates counts from time', () => {
  const { container } = render(
    <div data-keeps-reading-position><div role="feed">
      <TeamViewContext.Provider value="mix">
        <TurnAgents {...props} agents={[child]} clock={{ turn_id: 'turn-1', worked_ms: 5000 }} />
      </TeamViewContext.Provider>
    </div></div>
  );
  const toggle = screen.getByRole('button', { name: /Team/ });
  const feed = screen.getByRole('feed');
  const viewport = feed.parentElement!;
  Object.defineProperties(viewport, { clientHeight: { value: 500 }, scrollHeight: { value: 700 } });
  viewport.scrollTop = 200;
  fireEvent.click(toggle);
  const body = document.getElementById(toggle.getAttribute('aria-controls')!)!;
  vi.spyOn(body, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 300, 120));
  vi.spyOn(feed, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, -200, 300, 700));
  fireEvent.click(toggle);
  expect(feed.style.getPropertyValue('--team-fold-min')).toBe('700px');
  viewport.scrollTop = 150;
  fireEvent.scroll(viewport);
  expect(feed.style.getPropertyValue('--team-fold-min')).toBe('650px');
  viewport.scrollTop = 80;
  fireEvent.scroll(viewport);
  expect(feed).not.toHaveAttribute('data-team-fold');
  expect(container.querySelector('[data-count-pair]')).toHaveClass('gap-(--layout-xs)');
  expect(container.querySelector('[data-team-time]')).toHaveClass('border-l', 'type-trace-detail', 'face-app', 'figures-table');
  expect(toggle.querySelector('svg')).toHaveClass('text-white');
});

it('shows the live leader note and leaves the final answer to the transcript', () => {
  const team = (end?: number) => (
    <TeamViewContext.Provider value="mix">
      <TurnAgents {...props} clock={{ turn_id: 'turn-1', worked_ms: 75000 }} agents={[{ ...child, status: 'completed', finished_at: T0 + 500 }]}
        leader={{ start: T0, waits: [], end, note: 'Review complete.' }} />
    </TeamViewContext.Provider>
  );
  const view = renderOpen(team());
  expect(screen.getByText('1m 15s')).toBeInTheDocument();
  expect(view.container.querySelector('[data-team-time] svg')).toBeInTheDocument();
  const mark = view.container.querySelector('[data-count-pair] svg');
  expect(mark).toHaveClass('lucide-circle-check');
  expect(mark).toHaveAttribute('fill', 'none');
  expect(view.container.querySelector('[data-agent-row] svg')).toBeNull();
  expect(view.container.querySelector('[data-agent-row] > :first-child')).toHaveClass('text-ok-ink');
  expect(screen.getByText('Review complete.')).toBeInTheDocument();
  view.rerender(team(T0 + 1000));
  expect(screen.queryByText('Review complete.')).toBeNull();
  expect(screen.getByRole('list')).toBeInTheDocument();
  expect(screen.getByRole('region', { name: 'Subagents' })).not.toHaveClass('border');
  expect(screen.getByRole('region', { name: 'Subagents' })).not.toHaveClass('px-(--layout-md)');
  expect(view.container.querySelector('[data-team-line]')).toHaveClass('py-(--layout-fixed-7)', 'mouse:py-(--layout-fixed-5)');
});

describe('agent rows', () => {
  // A subagent asks only its leader. Its question is no status for a person.
  // A passed verdict is done; a failed verdict is failed; a cancel is cancelled.
  // Council run dependencies: a task that waits for earlier tasks is waiting, not failed.
  it('reads every status as one word, and a question to the leader as running', () => {
    const words = [
      { status: 'queued' }, { status: 'running' }, { question: 'Which branch?' },
      { pending_input: true }, { status: 'completed' },
      { status: 'completed', outcome: 'passed' }, { status: 'completed', outcome: 'failed' }, { status: 'failed' },
      { status: 'cancelled' }, { status: 'waiting' }, { status: 'blocked' },
    ].map((change) => agentStatus({ ...child, ...change } as AgentsAgent).text);
    expect(words).toEqual([
      'queued', 'running', 'running', 'running', 'done',
      'done', 'failed', 'failed', 'cancelled', 'waiting', 'blocked',
    ]);
  });

  // A task that its leader cancelled did not fail: its word is CANCELLED, in the yellow warning ink.
  it('shows a cancelled task as cancelled in the warning ink, not as failed', () => {
    expect(agentStatus({ ...child, status: 'cancelled' } as AgentsAgent)).toEqual({ text: 'cancelled', ink: 'text-warn' });
  });

  it('names an agent by its title, else by #N in the spawn order of its team', () => {
    const team = [
      { ...child, session_id: 'b', created_at: T0 + 2 },
      { ...child, session_id: 'a', created_at: T0 + 1, title: '  Map routes ' },
      { ...child, session_id: 'other', team_id: 'turn-2', created_at: T0 },
    ];
    expect(team.map((agent) => agentLabel(agent, team))).toEqual(['A2', 'Map routes', 'A1']);
  });

  // User report: an untitled agent of a later team stood as `A5 | A1`, two numbers for one agent.
  it('shows one identifier for an untitled agent: its task id, with only the role icon beside it', () => {
    const team = [4, 5].map((n) => ({ ...child, session_id: `v${n}`, id: `a${n}`, title: undefined, role: 'verify' as const, created_at: T0 + n }));
    expect(team.map((agent) => agentLabel(agent, team))).toEqual(['A4', 'A5']);
    renderOpen(<TeamViewContext.Provider value="mix">
      <AgentDock sid="leader" runningTurnId="turn-1" onOpen={vi.fn()} agents={team} />
    </TeamViewContext.Provider>);
    expect(document.body.textContent).not.toMatch(/A[12]/);
    expect(document.body.textContent).toContain('A4');
    expect(document.body.textContent).not.toContain('verify');
    expect(screen.getAllByRole('img', { name: 'verify' })).toHaveLength(2);
  });

  // User report 2026-11-21: each follow-up Council ping reset the time of an agent.
  // The store keeps the time of the ended tasks in worked_ms, so a row adds no earlier task.
  it('adds the current task to the stored time of an agent, and stops it while the agent does not work', () => {
    const queued = { ...child, status: 'queued' as const, worked_ms: 60_000, resumed_at: T0 + 160_000 };
    const resumed = { ...queued, status: 'running' as const, busy_started_at: T0 + 170_000 };
    expect(agentTime(resumed, T0 + 200_000)).toBe(90_000);
    // Cross-check 2026-11-22: the time in the queue is not work.
    expect(agentTime(queued, T0 + 200_000)).toBe(60_000);
    expect(agentTime({ ...queued, status: 'running' }, T0 + 200_000)).toBe(60_000);
    expect(agentTime({ ...queued, status: 'completed', worked_ms: 80_000, finished_at: T0 + 190_000 }, T0 + 999_000)).toBe(80_000);
    expect(agentTime({ ...resumed, worked_ms: 5_000, busy_started_at: T0 + 10_000 }, T0)).toBe(5_000);
  });

  it('times the current task: so far while it runs, its duration after, none while queued', () => {
    const resumed = { ...child, resumed_at: T0 + 60_000 };
    expect(agentTime(child, T0 + 45_000)).toBe(45_000);
    expect(agentTime(resumed, T0 + 90_000)).toBe(30_000);
    expect(agentTime({ ...resumed, status: 'completed', finished_at: T0 + 244_000 }, 0)).toBe(184_000);
    expect(agentTime({ ...child, status: 'queued' }, T0 + 9_000)).toBeUndefined();
    expect(agentTime({ ...child, status: 'failed' }, T0 + 9_000)).toBeUndefined();
    expect(agentTime({ ...child, created_at: undefined }, T0)).toBeUndefined();
    expect([0, 45_999, 184_000, 3_725_000].map(formatAgentTime)).toEqual(['0s', '45s', '3m 04s', '1h 02m']);
  });

  // The bars of a wide screen show which agents worked at the same time, and for how long.
  it('puts each task on the team time: an end to its end, a run to now, a queue from its spawn to the end', () => {
    const team = [
      { ...child, session_id: 'done', status: 'completed', finished_at: T0 + 30_000 },
      { ...child, session_id: 'run', created_at: T0 + 30_000, resumed_at: T0 + 60_000 },
      { ...child, session_id: 'wait', status: 'queued', created_at: T0 + 90_000 },
      { ...child, session_id: 'lost', status: 'failed', created_at: T0 + 10_000 },
    ] as AgentsAgent[];
    expect(Object.fromEntries(agentBars(team, T0 + 120_000))).toEqual({
      done: [{ start: 0, end: 0.25, isWaiting: false }],
      run: [{ start: 0.5, end: 1, isWaiting: false }],
      wait: [{ start: 0.75, end: 1, isWaiting: true }],
    });
    expect(agentBars([{ ...child, created_at: undefined }], T0).size).toBe(0);
  });

  // User report: two agents resumed two hours after their spawn stood as slivers at the right end of a 2h axis.
  it('starts the chart at the current tasks, so a resume does not squeeze them to the end', () => {
    const later = T0 + 7_200_000;
    const team = [
      { ...child, session_id: 'done', status: 'completed', resumed_at: later, finished_at: later + 40_000 },
      { ...child, session_id: 'run', resumed_at: later + 40_000 },
    ] as AgentsAgent[];
    expect(Object.fromEntries(agentBars(team, later + 80_000))).toEqual({
      done: [{ start: 0, end: 0.5, isWaiting: false }],
      run: [{ start: 0.5, end: 1, isWaiting: false }],
    });
    // The leader lane widens the chart to the start of its turn.
    const leader = { start: later - 80_000, waits: [] };
    expect(agentBars(team, later + 80_000, leader).get('done')).toEqual([{ start: 0.5, end: 0.75, isWaiting: false }]);
  });

  // User report: an agent failed on a provider error and resumed; the chart showed only its short
  // resumed task, as if the hour before it never happened.
  it('keeps a failed earlier run on the chart in the failed ink, with the time down to the resume', () => {
    const resumed = teamFixture.merged.find((row) => row.session_id === 'child-c') as AgentsAgent;
    const team = [{ ...resumed, status: 'completed', finished_at: 8_000 }] as AgentsAgent[];
    expect(agentBars(team, 8_000).get('child-c')).toEqual([
      { start: 0, end: 0.4, isWaiting: false, status: 'failed' },
      { start: 0.4, end: 0.6, isWaiting: true, status: 'failed' },
      { start: 0.6, end: 1, isWaiting: false },
    ]);
    // A completed earlier run is a done bar with no line after it.
    const done = [{ ...team[0], runs: [{ start: 3_000, end: 5_000, status: 'completed' }] }] as AgentsAgent[];
    expect(agentBars(done, 8_000).get('child-c')).toEqual([
      { start: 0, end: 0.4, isWaiting: false, status: 'done' },
      { start: 0.6, end: 1, isWaiting: false },
    ]);
  });

  it('counts recorded waits, not launches or Python source', () => {
    const steps = storySteps([{ status: 'running', blocks: [
      { code: '[child] = await council.run([task])', started_at: T0 + 1_000, duration_ms: 500 },
      { code: 'await other', started_at: T0 + 2_000, activity: waitActivity('council.wait', 3_000) },
      { status: 'running', code: 'await council.wait()', started_at: T0 + 9_000, activity: waitActivity('council.wait') },
      { code: 'await council.wait()', started_at: T0 + 10_000, duration_ms: 250 },
    ] }]);
    expect(leaderLane(T0, undefined, steps)).toEqual({
      start: T0, end: undefined, waits: [{ start: T0 + 2_000, end: T0 + 5_000 }, { start: T0 + 9_000 }], note: undefined,
    });
    // A finished turn drops a wait that never ended; a turn without a start has no lane.
    expect(leaderLane(T0, T0 + 20_000, steps)?.waits).toEqual([{ start: T0 + 2_000, end: T0 + 5_000 }]);
    expect(leaderLane(undefined, undefined, steps)).toBeUndefined();
    // A turn without a step list still has its lane.
    expect(leaderLane(T0, undefined, null)).toEqual({ start: T0, end: undefined, waits: [], note: undefined });
  });

  // User request: the leader row says what the leader does now, like the note of an agent.
  it('notes the newest prose of the leader', () => {
    const steps = storySteps([
      { assistant_prose: 'I start **two** reviewers.' },
      { assistant_prose: 'Both run; I read the dock code meanwhile.' },
      { assistant_prose: '  ' },
    ]);
    expect(leaderLane(T0, undefined, steps)?.note).toBe('Both run; I read the dock code meanwhile.');
    expect(leaderLane(T0, undefined, [steps[0]])?.note).toBe('I start **two** reviewers.');
  });

  it('uses the displayed prose when a step replaces the raw stream', () => {
    const steps = storySteps([{ assistant_prose: 'raw', presentation_content: [
      { type: 'prose' as const, id: 'p', markdown: 'Reading the tests.' },
    ] }]);
    expect(leaderLane(T0, undefined, steps)?.note).toBe('Reading the tests.');
  });

  it('splits the leader lane into work and waits, cut to the lane, an overlap counted once', () => {
    const leader = { start: T0, end: T0 + 10_000, waits: [
      { start: T0 + 2_000, end: T0 + 4_000 }, { start: T0 + 3_000, end: T0 + 5_000 }, { start: T0 + 8_000 },
    ] };
    expect(leaderParts(leader, T0 + 60_000).map((part) => [part.start - T0, part.end - T0, part.isWaiting])).toEqual([
      [0, 2_000, false], [2_000, 4_000, true], [4_000, 5_000, true], [5_000, 8_000, false], [8_000, 10_000, true],
    ]);
  });

  it('marks the time axis on a round step, with at most five marks', () => {
    expect(axisMarks(262_000)).toEqual([0, 60_000, 120_000, 180_000, 240_000]);
    expect(axisMarks(40_000)).toEqual([0, 10_000, 20_000, 30_000, 40_000]);
    expect(axisMarks(50_000)).toEqual([0, 15_000, 30_000, 45_000]);
  });

  // On a wide screen the note of an agent stands beside its title, and the timeline replaces the notes.
  it('shows the notes on a wide screen, swaps them for the timeline, and opens the session from a row', () => {
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: query.includes('min-width: 640px'), media: query, addEventListener: () => {}, removeEventListener: () => {},
    }));
    const onOpen = vi.fn();
    renderOpen(<TurnAgents {...props} onOpen={onOpen} agents={[
      { ...child, note: 'Reading the routes' },
      { ...child, session_id: 'done', status: 'completed', finished_at: T0 + 9_000 },
    ]} />);
    expect(screen.getByText('Reading the routes')).toBeInTheDocument();
    fireEvent.click(screen.getByRole('button', { name: 'Timeline' }));
    // User report: the timeline lost the newest notes. The legend keeps them.
    expect(within(screen.getByRole('list', { name: 'Legend' })).getByText('Reading the routes')).toBeInTheDocument();
    expect(screen.getByRole('button', { name: 'Timeline' })).toHaveAttribute('aria-pressed', 'true');
    const [, done] = screen.getAllByRole('button').filter((row) => row.hasAttribute('data-agent-row'));
    fireEvent.click(done);
    expect(onOpen).toHaveBeenCalledWith('done');
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument();
  });

  // User report: in the dock, the titles of an AUDIT team and an IMPLEMENT team did not line up.
  it('gives the ROLE column one width in every team', () => {
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: query.includes('min-width: 640px'), media: query, addEventListener: () => {}, removeEventListener: () => {},
    }));
    render(<>
      <TurnAgents {...props} placement="dock" agents={[{ ...child, session_id: 'a', role: 'verify' }]} />
      <TurnAgents {...props} placement="dock" agents={[{ ...child, session_id: 'i', team_id: 'turn-2', role: 'implement' }]} />
    </>);
    const widths = ['a', 'i'].map((sid) =>
      document.querySelector(`[data-agent-row="${sid}"]`)!.closest<HTMLElement>('[style]')!.style.getPropertyValue('--role'));
    expect(widths[0]).not.toBe('');
    expect(widths[0]).toBe(widths[1]);
  });

  // User report: after a gateway restart, the rows of agents without a role read AGENT, as if AGENT were a role.
  it('marks an agent without a role with a dash, not with a role word', () => {
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: query.includes('min-width: 640px'), media: query, addEventListener: () => {}, removeEventListener: () => {},
    }));
    render(<TurnAgents {...props} placement="dock" agents={[child]} />);
    const row = document.querySelector('[data-agent-row="child"]') as HTMLElement;
    expect(row.firstElementChild?.textContent).toBe('—');
  });

  // User request: the chart names each lane by a short key, L for the leader and A1, A2 for the agents,
  // and the legend under it gives each key its role, title and newest note.
  it('keys the lanes of the chart, with the leader first, and explains each key with its note in the legend', () => {
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: query.includes('min-width: 640px'), media: query, addEventListener: () => {}, removeEventListener: () => {},
    }));
    const leader = { start: T0 - 10_000, end: T0 + 20_000, waits: [{ start: T0, end: T0 + 12_000 }], note: 'Both reviews pass.' };
    renderOpen(<TurnAgents {...props} leader={leader} agents={[
      { ...child, title: 'Companion review', role: 'verify' as const, status: 'completed', finished_at: T0 + 9_000, result: 'All **12** keys pass' },
      { ...child, session_id: 'tui', title: 'TUI review', role: 'verify' as const, status: 'completed', finished_at: T0 + 15_000 },
    ]} />);
    fireEvent.click(screen.getByRole('button', { name: 'Timeline' }));
    const lanes = within(screen.getByRole('list', { name: 'Timeline' })).getAllByRole('listitem').map((lane) => lane.textContent);
    expect(lanes).toEqual(['L leader30s (waited 12s)done', 'A1 Companion review9sdone', 'A2 TUI review15sdone']);
    const legend = within(screen.getByRole('list', { name: 'Legend' })).getAllByRole('listitem').map((row) => row.textContent);
    expect(legend).toEqual(['Lleader(waited 12s)Both reviews pass.', 'A1verifyCompanion reviewAll 12 keys pass', 'A2verifyTUI review']);
  });

  // User report 2026-11-10: a team finished on a phone, and the phone had no control to open its timeline.
  it('opens the timeline of a team on a phone, in the transcript and in the dock', () => {
    vi.stubGlobal('matchMedia', (query: string) => ({ matches: false, media: query, addEventListener: () => {}, removeEventListener: () => {} }));
    const agents = [
      { ...child, title: 'Companion review', status: 'completed' as const, finished_at: T0 + 9_000 },
      { ...child, session_id: 'tui', title: 'TUI review', status: 'running' as const },
    ];
    const { unmount } = renderOpen(<TurnAgents {...props} agents={agents.map((agent) => ({ ...agent, status: 'completed' as const, finished_at: T0 + 9_000 }))} />);
    fireEvent.click(screen.getByRole('button', { name: 'Timeline' }));
    expect(within(screen.getByRole('list', { name: 'Timeline' })).getAllByRole('listitem')).toHaveLength(2);
    unmount();
    render(<AgentDock sid="leader" runningTurnId="turn-1" onOpen={vi.fn()} agents={agents} />);
    fireEvent.click(screen.getByRole('button', { name: 'Timeline' }));
    expect(within(screen.getByRole('list', { name: 'Timeline' })).getAllByRole('listitem')).toHaveLength(2);
  });

  it('shows what a working agent does now: its newest note or its task, then its result', () => {
    const asks = { question: 'Keep the old API?' };
    expect(agentUpdate({ ...child, ...asks, note: 'The bug is in tokenize', activity: 'Read ~/a.rs' })).toBe('The bug is in tokenize');
    // User report 2026-12-22: a raw command stood where the note belongs. Activity is never a note.
    expect(agentUpdate({ ...child, task: 'Check the links.', activity: 'head -60 a.rs' })).toBe('Check the links.');
    expect(agentUpdate({ ...child, status: 'queued', task: '  Check the links.\nReport the dead ones.' })).toBe('Check the links.');
    expect(agentUpdate({ ...child, status: 'completed', note: 'Old note', result: 'All pass' })).toBe('All pass');
    // Without a result, the update gives the end that `failed` hides.
    // STATUS already says CANCELLED: the update does not say it again.
    expect(agentUpdate({ ...child, status: 'cancelled', note: 'Old note' })).toBeUndefined();
    expect(agentUpdate({ ...child, status: 'failed', result: 'Read 41 of 60 files' })).toBe('Read 41 of 60 files');
    expect(agentUpdate({ ...child, status: 'failed' })).toBeUndefined();
    renderOpen(<TurnAgents {...props} agents={[{ ...child, ...asks, note: 'The bug is in tokenize' }]} />);
    expect(rowTexts()[0]).toMatch(/^—A1The bug is in tokenize/);
    expect(screen.queryByText(/old API/)).not.toBeInTheDocument();
  });

  it('shows no command under an agent that has no note yet', () => {
    const agent = { ...child, status: 'running' as const, activity: 'head -60 a.rs' };
    const tree = (row: AgentsAgent) => <TeamViewContext.Provider value="mix">
      <TurnAgents {...props} agents={[row]} />
    </TeamViewContext.Provider>;
    const view = renderOpen(tree(agent));
    expect(view.container).not.toHaveTextContent('head -60');
    view.rerender(tree({ ...agent, note: 'Reading the parser.' }));
    fireEvent.click(screen.getByRole('button', { name: /^A1/, expanded: false }));
    expect(screen.getByText('Reading the parser.')).toBeInTheDocument();
  });

  it('keeps the spawn order whatever the status', () => {
    renderOpen(<TurnAgents {...props} agents={[
      { ...child, session_id: 'late', created_at: T0 + 5, pending_input: true },
      { ...child, session_id: 'early', created_at: T0 + 1, status: 'completed' },
    ]} />);
    expect(rowTexts()).toEqual([expect.stringMatching(/^—A1done$/), expect.stringMatching(/^—A2Verify the contract.*\d+[hms]running$/)]);
  });

  // A form of a subagent opens in the form prompt of the leader session, like any
  // other form. Its row has no control for it.
  it('shows an agent with an open form as running, with no control for its question', () => {
    const onOpen = vi.fn();
    renderOpen(<TurnAgents {...props} onOpen={onOpen} agents={[
      { ...child, pending_input: true },
      { ...child, session_id: 'asks', question: 'Keep the old API?' },
    ]} />);
    expect(screen.queryByText('needs you')).not.toBeInTheDocument();
    expect(screen.queryByRole('button', { name: /^(Answer|Later)/ })).not.toBeInTheDocument();
    expect(screen.queryByText('Keep the old API?')).not.toBeInTheDocument();
  });

  // User report 2026-11-17: the row of a task that waited for an earlier task opened an empty
  // session with the new-session cue, and its note did not name the task it waited for.
  it('opens no session for a task that did not start, and names the tasks it waits for', () => {
    const onOpen = vi.fn();
    const first = { ...child, session_id: 'first', id: 'a1', status: 'completed' as const };
    const second = { ...child, session_id: 'second', id: 'a2', title: 'Implement' };
    const third = { ...child, session_id: 'third', id: 'a3', title: 'Verify', status: 'waiting' as const, after: ['a1', 'a2'] };
    renderOpen(<TurnAgents {...props} onOpen={onOpen} agents={[first, second, third]} />);
    const row = screen.getByRole('button', { name: /^—Verify/ });
    expect(row).toBeDisabled();
    fireEvent.click(row);
    expect(onOpen).not.toHaveBeenCalled();
    expect(within(row).getByText('waiting for a2')).toBeInTheDocument();
    expect(agentUpdate({ ...third, status: 'blocked' }, [first, { ...second, status: 'failed' }, third])).toBe('a2 did not complete');
  });

  // User report 2026-11-03: a row opened a sheet with an Open button before the agent session.
  it('opens the session of an agent from its row, with no sheet between', () => {
    const onOpen = vi.fn();
    renderOpen(<TurnAgents {...props} onOpen={onOpen} agents={[child, { ...child, session_id: 'second' }]} />);
    fireEvent.click(screen.getByRole('button', { name: /^—A2/ }));
    expect(onOpen).toHaveBeenCalledExactlyOnceWith('second');
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument();
  });

});

describe('agent row notes', () => {
  // User report 2026-11-02: a row showed the Markdown markers of a note.
  it('keeps one line of inline Markdown in a note, without block markers', () => {
    expect(agentUpdate({ ...child, note: '## Done\n**Fixing** the `parser`' })).toBe('Done **Fixing** the `parser`');
  });

  // User report: TEAM notes showed raw text, not rendered Markdown.
  it('renders the inline Markdown of a note in its row', () => {
    renderOpen(<TurnAgents {...props} agents={[{ ...child, note: '**Fixing** the `parser`' }]} />);
    expect(screen.getByText('Fixing').tagName).toBe('STRONG');
    expect(screen.getByText('parser').tagName).toBe('CODE');
    expect(rowTexts()[0]).not.toContain('**');
  });

  // User report 2026-11-27: a task that starts with `# Goal` showed only `Goal` in its row.
  it('shows the line under the heading of a task, not the heading', () => {
    expect(agentUpdate({ ...child, status: 'queued', task: '# Goal\nFix the **parser**.\n## Files\n- a.rs' })).toBe('Fix the **parser**.');
  });
});

describe('team line', () => {
  // User report 2026-11-22: the app joined the work of the agent rows to get the team time. The
  // store keeps the clock of each team, so the app adds only the time of the work that runs now.
  it('shows the stored clock of the team, and adds only the time of the work that runs now', () => {
    expect(teamClockTime(undefined, T0)).toBeUndefined();
    expect(teamClockTime({ turn_id: 'turn-1', worked_ms: 60_000, busy_started_at: T0 }, T0 + 30_000)).toBe(90_000);
    expect(teamClockTime({ turn_id: 'turn-1', worked_ms: 80_000 }, T0 + 999_000)).toBe(80_000);
    expect(teamClockTime({ turn_id: 'turn-1', worked_ms: 5_000, busy_started_at: T0 + 10_000 }, T0)).toBe(5_000);
  });

  // User request 2026-11-19: a team in the transcript starts folded to its team line.
  it('folds a team of the transcript to its line, and opens it from the line or from Timeline', () => {
    const agents = [child, { ...child, session_id: 'b' }].map((agent) => ({ ...agent, status: 'completed' as const, finished_at: T0 + 9_000 }));
    render(<TurnAgents {...props} agents={agents} />);
    const fold = screen.getByRole('button', { name: /^team/, expanded: false });
    expect(rowTexts()).toEqual([]);
    fireEvent.click(fold);
    expect(fold).toHaveAttribute('aria-expanded', 'true');
    expect(rowTexts()).toHaveLength(2);
    fireEvent.click(fold);
    expect(rowTexts()).toEqual([]);
    // User request: a folded team shows no Timeline control; the open table does.
    expect(screen.queryByRole('button', { name: 'Timeline' })).toBeNull();
    fireEvent.click(fold);
    fireEvent.click(screen.getByRole('button', { name: 'Timeline' }));
    expect(within(screen.getByRole('list', { name: 'Timeline' })).getAllByRole('listitem')).toHaveLength(2);
  });

  // User request: an ended team has no status dots; each row shows its status. A failure stays as words.
  it('drops the dots once the team ended and names its failures', () => {
    const ended = (status: AgentsAgent['status'], n: number) => ({ ...child, session_id: `e${n}`, status, finished_at: T0 + 9_000 });
    const { unmount } = render(<TurnAgents {...props} agents={[ended('completed', 1), ended('completed', 2)]} />);
    const line = () => screen.getByRole('region', { name: 'Subagents' }).querySelector('[data-team-line]')!;
    expect(line().querySelector('[data-team-dots]')).toBeNull();
    expect(line()).toHaveTextContent(/^team$/);
    unmount();
    render(<TurnAgents {...props} agents={[ended('completed', 1), ended('failed', 2)]} />);
    expect(line()).toHaveTextContent(/^team1 failed$/);
  });

  it('ticks the team time on the team line while an agent runs', () => {
    vi.useFakeTimers({ now: T0 + 200_000 });
    renderOpen(<TurnAgents {...props} agents={[{ ...child, role: 'research' }]} clock={{ turn_id: 'turn-1', worked_ms: 0, busy_started_at: T0 }} />);
    const line = () => screen.getByRole('region', { name: 'Subagents' }).querySelector('[data-team-line]');
    expect(line()).toHaveTextContent(/^team3m 20s$/);
    act(() => { vi.advanceTimersByTime(2000); });
    expect(line()).toHaveTextContent(/^team3m 22s$/);
    vi.useRealTimers();
  });

  // User request 2026-11-21: the team line shows a status dot for each agent, three at most, then `+N more`.
  it('shows three status dots on the team line and counts the other agents', () => {
    const statuses = ['completed', 'running', 'failed', 'running', 'waiting'] as const;
    render(<TurnAgents {...props} agents={statuses.map((status, n) => ({ ...child, session_id: `s${n}`, title: `Task ${n + 1}`, status, created_at: T0 + n }))} />);
    const line = screen.getByRole('region', { name: 'Subagents' }).querySelector('[data-team-line]')!;
    expect(within(line as HTMLElement).getByRole('img')).toHaveAccessibleName('Task 1 done, Task 2 running, Task 3 failed, Task 4 running, Task 5 waiting');
    expect(line.querySelectorAll('[role="img"] > span')).toHaveLength(3);
    expect(line).toHaveTextContent(/^team\+2 more/);
  });

});

describe('teams', () => {
  it('groups agents by the turn that started them, in start order', () => {
    const groups = agentsByTurn([
      child,
      { ...child, session_id: 'later', team_id: 'turn-2' },
      { ...child, session_id: 'second', team_id: 'turn-1' },
    ]);
    expect(groups.get('turn-1')?.map((agent) => agent.session_id)).toEqual(['child', 'second']);
    expect(groups.get('turn-2')?.map((agent) => agent.session_id)).toEqual(['later']);
  });

  it('docks the team of the running turn and each team with a live agent, of this leader only', () => {
    const done = { ...child, status: 'completed' as const };
    const agents = [
      { ...done, session_id: 'now', team_id: 'turn-3' },
      { ...done, session_id: 'old', team_id: 'turn-1' },
      { ...child, session_id: 'still', team_id: 'turn-2' },
      { ...child, session_id: 'grandchild', team_id: 'child-turn', parent_id: 'still' },
    ];
    expect(dockTeams(agents, 'leader', 'turn-3').map((team) => team[0].team_id)).toEqual(['turn-3', 'turn-2']);
    expect(dockTeams(agents, 'leader').map((team) => team[0].team_id)).toEqual(['turn-2']);
    expect(dockTeams([], 'leader', 'turn-3')).toEqual([]);
  });

  // User report 2026-11-19: a turn that pinged its agents with a follow-up task showed no team.
  it('shows an agent in the turn that started it and in each turn that pinged it', () => {
    const pinged = { ...child, session_id: 'pinged', turn_ids: ['turn-1', 'turn-3'] };
    const groups = agentsByTurn([pinged, { ...child, session_id: 'new', team_id: 'turn-3' }]);
    expect(groups.get('turn-1')?.map((agent) => agent.session_id)).toEqual(['pinged']);
    expect(groups.get('turn-3')?.map((agent) => agent.session_id)).toEqual(['pinged', 'new']);
    expect(dockTeams([pinged, { ...child, session_id: 'new', team_id: 'turn-3' }], 'leader', 'turn-3').map((team) => team.map((agent) => agent.session_id)))
      .toEqual([['pinged', 'new']]);
    const turn = (turn_id: string, agents: AgentsAgent[]) => ({ turn_id, agents }) as unknown as HeldTurn;
    expect(storedAgents([turn('turn-1', [pinged]), turn('turn-3', [pinged])]).map((agent) => agent.session_id)).toEqual(['pinged']);
  });
});

// User request: a phone row read ROLE first and the title below it. The title leads on the left;
// ROLE, STATUS and then TIME stand on the right.
it('lays out a phone row as title left, then role, status and time on the right', () => {
  vi.stubGlobal('matchMedia', (query: string) => ({ matches: false, media: query, addEventListener: () => {}, removeEventListener: () => {} }));
  renderOpen(<TurnAgents {...props} agents={[{ ...child, title: 'Isolate votes', role: 'implement', status: 'completed', finished_at: T0 + 9_000 }]} />);
  const row = document.querySelector('[data-agent-row="child"]') as HTMLElement;
  expect(row).toHaveClass('grid-cols-[minmax(0,1fr)_auto_auto]');
  const title = screen.getByText('Isolate votes').closest('[class*="order-"]') as HTMLElement;
  expect(title).toHaveClass('order-1');
  expect(screen.getByText('implement')).toHaveClass('order-2');
  const end = row.querySelector('[data-phone-end]') as HTMLElement;
  expect(end).toHaveClass('order-3');
  expect(within(end).getByText('done')).toBeInTheDocument();
  expect(within(end).getByText(/\d+s$/)).toHaveClass('order-last');
});

// User report 2026-11-09: a stored team card showed its agents and no leader. Each team table
// starts with the leader row; it opens nothing.
describe('leader row', () => {
  const wide = (isWide: boolean) => vi.stubGlobal('matchMedia', (query: string) => ({
    matches: isWide && query.includes('min-width: 640px'), media: query, addEventListener: () => {}, removeEventListener: () => {},
  }));
  const turn = (status: string) => ({
    turn_id: 'turn-1', status, created_at: T0 - 10_000, duration_ms: 30_000,
    ...storyTrace([{ blocks: [{ code: 'council.wait([child])', started_at: T0, duration_ms: 12_000, activity: waitActivity('council.wait', 12_000) }] }]),
    content: [{ id: 'answer', type: 'prose', markdown: '**Both** reviews pass.' }],
  }) as unknown as HeldTurn;
  const team = [
    { ...child, title: 'Companion review', role: 'verify' as const, status: 'completed' as const, finished_at: T0 + 9_000 },
    { ...child, session_id: 'tui', title: 'TUI review', role: 'verify' as const, status: 'completed' as const, finished_at: T0 + 15_000 },
  ];
  const tableRows = () => [...document.querySelectorAll('[data-leader-row], [data-agent-row]')].map((row) => row.textContent);

  it.each([true, false])('puts the leader of a stored turn first, with its wait, answer, time and status (wide: %s)', (isWide) => {
    wide(isWide);
    renderOpen(<TurnAgents {...props} agents={team} leader={storedLeaderLane(turn('done'))} />);
    const rows = tableRows();
    expect(rows).toHaveLength(3);
    expect(rows[0]).toMatch(/^leaderBoth reviews pass\.30s \(waited 12s\)done$/);
    expect(rows[1]).toMatch(/^verifyCompanion review/);
    expect(document.querySelector('[data-leader-row]')?.closest('button')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Timeline' }));
    const legend = screen.getByRole('list', { name: 'Legend' });
    const note = within(legend).getByText(/reviews pass\./);
    expect(note.closest('.max-sm\\:hidden')).toBeNull();
  });

  // Verifier report 2026-11-09: on a real stored turn the leader row said `waited 0s` and showed no
  // answer. A stored block has no start, and the answer is the prose of the turn. Fields from `GET /v1/sessions/<id>/transcript`.
  it('reads the waits and the answer of a stored turn in the shape that the gateway sends', () => {
    wide(true);
    const stored = {
      turn_id: '4cc04bcd', status: 'done', created_at: 1794213400187, duration_ms: 12414,
      content: [{ id: 'p1', type: 'prose', markdown: 'Both subagents finished, and each replied with the text it was given:\n\n- **Echo one** (research, `a1`): **one**' }],
      ...storyTrace([
        { started_at: 1794213404575, duration_ms: 3239, blocks: [{ duration_ms: 3239, code: 'w = await memo.wake()\nr = await council.run([\n    {"task": "Reply"},\n])' }] },
        { started_at: 1794213410253, duration_ms: 36, assistant_prose: "Both are still running. I'll wait for them to finish.",
          blocks: [{ duration_ms: 36, code: 'res = await council.wait(session_ids=ids)', activity: waitActivity('council.wait', 36) }] },
        { duration_ms: 0 },
      ]),
    } as unknown as HeldTurn;
    const leader = storedLeaderLane(stored);
    expect(leader?.waits).toEqual([
      { start: 1794213410289 - 36, end: 1794213410289 },
    ]);
    renderOpen(<TurnAgents {...props} agents={team} leader={leader} />);
    expect(tableRows()[0]).toBe('leaderBoth subagents finished, and each replied with the text it was given:12s (waited 0s)done');
  });

  // User request 2026-12-02: a leader row with only its time and status repeats the session.
  it.each([true, false])('shows a leader without a note only in the timeline (wide: %s)', (isWide) => {
    wide(isWide);
    renderOpen(<TurnAgents {...props} agents={team} leader={leaderLane(T0 - 10_000, T0 + 20_000)} />);
    expect(document.querySelector('[data-leader-row]')).toBeNull();
    expect(tableRows()).toHaveLength(2);
    fireEvent.click(screen.getByRole('button', { name: 'Timeline' }));
    const lanes = within(screen.getByRole('list', { name: 'Timeline' })).getAllByRole('listitem').map((lane) => lane.textContent?.split(' ')[0]);
    expect(lanes[0]).toBe('L');
  });

  // User report 2026-12: a turn that the user cancelled showed its leader as FAILED. A stop is
  // cancelled; only an error is failed. A stop of the gateway is neither.
  it.each([
    ['interrupted', undefined, 'stopped'],
    ['interrupted', 'cancelled', 'cancelled'],
    ['cancelled', undefined, 'cancelled'],
    ['done', 'cancelled', 'cancelled'],
    ['error', undefined, 'failed'],
    ['failed', undefined, 'failed'],
  ])('marks the leader of a stored %s turn (prior outcome %s) as %s', (status, prior, word) => {
    wide(true);
    const stored = { ...turn(status), prior_outcome: prior } as unknown as HeldTurn;
    renderOpen(<TurnAgents {...props} agents={team} leader={storedLeaderLane(stored)} />);
    expect(document.querySelector('[data-leader-row]')).toHaveTextContent(new RegExp(`30s \\(waited 12s\\)${word}$`));
  });

  // Regression, issue #460: four children of an earlier turn and two of the running turn split the
  // dock into two charts. The new children were A1 and A2 again, and the leader stood in both.
  it('draws every docked child on one chart, keyed by its task id, under one leader lane', () => {
    wide(true);
    vi.useFakeTimers({ now: T0 + 5_000 });
    const leader = leaderLane(T0 - 10_000, undefined, storySteps([{ assistant_prose: 'I wait for both implementers.' }]));
    const early = [1, 2, 3, 4].map((n) => ({ ...child, session_id: `r${n}`, id: `a${n}`, team_id: 'turn-0', role: 'research' as const, title: `Read ${n}`, created_at: T0 - 7_000_000 + n }));
    const late = [5, 6].map((n) => ({ ...child, session_id: `i${n}`, id: `a${n}`, role: 'implement' as const, title: `Write ${n}`, created_at: T0 - 9_000 + n }));
    render(<AgentDock sid="leader" runningTurnId="turn-1" onOpen={vi.fn()} leader={leader} agents={[...early, ...late]} />);
    fireEvent.click(screen.getByRole('button', { name: 'Timeline' }));
    const lanes = within(screen.getByRole('list', { name: 'Timeline' })).getAllByRole('listitem').map((lane) => lane.textContent?.split(' ')[0]);
    expect(lanes).toEqual(['L', 'A1', 'A2', 'A3', 'A4', 'A5', 'A6']);
    const legend = within(screen.getByRole('list', { name: 'Legend' })).getAllByRole('listitem').map((row) => row.textContent);
    expect(legend.slice(1)).toEqual([1, 2, 3, 4, 5, 6].map((n) => `A${n}${n < 5 ? 'researchRead' : 'implementWrite'} ${n}Verify the contract`));
  });

  // Issue #460: a team of a later turn keeps the task ids of its children, so the keys match a5 and a6.
  it('keys the lanes of a later team by the task ids of its children', () => {
    wide(true);
    renderOpen(<TurnAgents {...props} isTimeline agents={[5, 6].map((n) => ({ ...child, session_id: `i${n}`, id: `a${n}`, status: 'completed' as const, finished_at: T0 + n * 1_000 }))} />);
    const lanes = within(screen.getByRole('list', { name: 'Timeline' })).getAllByRole('listitem').map((lane) => lane.textContent?.split(' ')[0]);
    expect(lanes).toEqual(['A5', 'A6']);
  });

  it('puts the running leader first in the dock, once for all docked teams', () => {
    wide(true);
    vi.useFakeTimers({ now: T0 + 5_000 });
    const leader = leaderLane(T0 - 10_000, undefined, storySteps([{ assistant_prose: 'I wait for the reviews.' }]));
    render(<AgentDock sid="leader" runningTurnId="turn-1" onOpen={vi.fn()} leader={leader}
      agents={[child, { ...child, session_id: 'old', team_id: 'turn-0' }]} />);
    fireEvent.click(screen.getByRole('button', { expanded: false }));
    expect(tableRows()).toEqual([
      'leaderI wait for the reviews.15srunning',
      expect.stringMatching(/^—A1/),
      expect.stringMatching(/^—A1/),
    ]);
  });
});

/** A real session hub over a fake stream: a test emits gateway frames into it. */
function streamHub(rememberAgents = vi.fn()) {
  const transport = attachTransport({ rememberAgents }, { autoAttach: true });
  const hub = new SessionSubscriptionHub(transport.client);
  hub.subscribeSession('leader', () => {});
  return {
    hub,
    emit: (event: Record<string, unknown>) => act(() => transport.streams[0].emit(event as SseEvent)),
    async refresh() {
      await act(async () => { hub.refreshSession('leader'); });
    },
    detail(agents: AgentsAgent[] = [], extra: Record<string, unknown> = {}) {
      const attachId = transport.control.mock.calls.at(-1)?.[1].attach[0]?.attach_id;
      this.emit({ type: 'session.detail', session_id: 'leader', attach_id: attachId, agents, ...extra });
    },
  };
}

function TeamView({ client, sid, stored }: { client: GatewayClient; sid: string; stored?: AgentsAgent[] }) {
  const team = useAgentTeam(client, sid, stored);
  return <TurnAgents agents={team.agents} onOpen={vi.fn()} placement="dock" />;
}

function ClockView({ client, sid }: { client: GatewayClient; sid: string }) {
  const team = useAgentTeam(client, sid);
  return <TurnAgents agents={team.agents} clock={team.clocks.get('turn-1')} onOpen={vi.fn()} />;
}

function Team({ hub = null, ...props }: { client: GatewayClient; sid: string; stored?: AgentsAgent[]; hub?: SessionSubscriptionHub | null }) {
  return <SessionEventsContext.Provider value={hub}><TeamView {...props} /></SessionEventsContext.Provider>;
}

const fakeClient = (more: Record<string, unknown> = {}) => ({ ...more }) as unknown as GatewayClient;

describe('agent team reader', () => {
  let hub: SessionSubscriptionHub | null = null;
  afterEach(() => {
    hub?.dispose();
    hub = null;
  });

  // The detail frame of each attach gives the team. A fresh detail
  // replaces the team, so a row that the stream lost while it was down does not stay.
  it('shows the rows of the detail frame, merges each push, and replaces them on a reconnect', async () => {
    const remember = vi.fn();
    const stream = streamHub(remember);
    hub = stream.hub;
    render(<Team client={fakeClient()} sid="leader" hub={hub} />);
    await act(async () => {});
    stream.detail([child]);
    expect(rowTexts()).toEqual([expect.stringMatching(/running$/)]);
    stream.emit({ type: 'session.team_updated', session_id: 'leader', team: { active: 1, total: 2 },
      agents: [{ ...child, session_id: 'second', status: 'queued' }] });
    expect(rowTexts().filter((text) => text?.startsWith('—A'))).toHaveLength(2);
    await stream.refresh();
    stream.detail([{ ...child, status: 'completed' }]);
    expect(screen.getByText('done')).toBeInTheDocument();
    expect(rowTexts().filter((text) => text?.startsWith('—A'))).toHaveLength(1);
    expect(remember).toHaveBeenLastCalledWith('leader', [{ ...child, status: 'completed' }]);
    await stream.refresh();
    stream.detail();
    expect(screen.queryByRole('button', { name: /^—A1/ })).not.toBeInTheDocument();
  });

  // User report 2026-11-22: the gateway gives the stored clock of each team. The detail frame
  // replaces the clocks, and a push replaces the clock of its leader turn.
  it('shows the team clock of the detail frame, then the clock of each push', async () => {
    vi.useFakeTimers({ now: T0 + 90_000 });
    const stream = streamHub();
    hub = stream.hub;
    render(<SessionEventsContext.Provider value={hub}><ClockView client={fakeClient()} sid="leader" /></SessionEventsContext.Provider>);
    const line = () => screen.getByRole('region', { name: 'Subagents' }).querySelector('[data-team-line]');
    await act(async () => {});
    stream.detail([child], { team_clocks: [{ turn_id: 'turn-1', worked_ms: 0, busy_started_at: T0 }] });
    expect(line()).toHaveTextContent(`team${formatAgentTime(90_000)}`);
    stream.emit({ type: 'session.team_updated', session_id: 'leader', team: { active: 0, total: 1 },
      agents: [{ ...child, status: 'completed', finished_at: T0 + 60_000 }], team_clocks: [{ turn_id: 'turn-1', worked_ms: 60_000 }] });
    expect(line()).toHaveTextContent(`team${formatAgentTime(60_000)}`);
    await stream.refresh();
    stream.detail([{ ...child, status: 'completed' }]);
    expect(line()).toHaveTextContent(/^team$/);
  });

  // Before the first detail frame of this app run, the team of the last visit shows at once.
  // A transcript row is newer than that cached row, but older than a stream row.
  it('shows the cached team before the detail frame, under the transcript rows', async () => {
    const stream = streamHub();
    hub = stream.hub;
    const cachedAgents = vi.fn().mockReturnValue([child]);
    render(<Team client={fakeClient({ cachedAgents })} sid="leader" stored={[{ ...child, status: 'completed' }]} hub={hub} />);
    expect(screen.getByText('done')).toBeInTheDocument();
    await act(async () => {});
    stream.detail([{ ...child, status: 'running' }]);
    expect(rowTexts()).toEqual([expect.stringMatching(/running$/)]);
  });

  // User report 2026-12-09: on each visit of a session, the team line showed without its time
  // first, and the time came in only with the detail frame. The clock of the last visit shows at once.
  it('shows the cached team clock before the detail frame, then the clock of the stream', async () => {
    vi.useFakeTimers({ now: T0 + 90_000 });
    const stream = streamHub();
    hub = stream.hub;
    const client = fakeClient({
      cachedAgents: () => [{ ...child, status: 'completed' }],
      cachedTeamClocks: () => [{ turn_id: 'turn-1', worked_ms: 60_000 }],
    });
    render(<SessionEventsContext.Provider value={hub}><ClockView client={client} sid="leader" /></SessionEventsContext.Provider>);
    const line = () => screen.getByRole('region', { name: 'Subagents' }).querySelector('[data-team-line]');
    expect(line()).toHaveTextContent(`team${formatAgentTime(60_000)}`);
    await act(async () => {});
    stream.detail([{ ...child, status: 'completed' }], { team_clocks: [{ turn_id: 'turn-1', worked_ms: 61_000 }] });
    expect(line()).toHaveTextContent(`team${formatAgentTime(61_000)}`);
  });

  it('keeps the clocks of the stream for the next visit', async () => {
    const rememberTeamClocks = vi.fn();
    const transport = attachTransport({ rememberAgents: vi.fn(), rememberTeamClocks }, { autoAttach: true });
    hub = new SessionSubscriptionHub(transport.client);
    hub.subscribeSession('leader', () => {});
    await act(async () => {});
    const attachId = transport.control.mock.calls.at(-1)?.[1].attach[0]?.attach_id;
    act(() => transport.streams[0].emit({ type: 'session.detail', session_id: 'leader', attach_id: attachId, agents: [child],
      team_clocks: [{ turn_id: 'turn-1', worked_ms: 5_000 }] } as unknown as SseEvent));
    expect(rememberTeamClocks).toHaveBeenLastCalledWith('leader', [{ turn_id: 'turn-1', worked_ms: 5_000 }]);
  });

  // Cross-check 2026-11-22: the delete of a child that worked left its row and its running clock
  // in the app until the next connect.
  it('drops the row of a deleted child, also the row that a transcript turn gave', async () => {
    const stream = streamHub();
    hub = stream.hub;
    render(<Team client={fakeClient()} sid="leader" stored={[child]} hub={hub} />);
    await act(async () => {});
    stream.detail([child], { team_clocks: [{ turn_id: 'turn-1', worked_ms: 0, busy_started_at: T0 }] });
    expect(rowTexts()).toEqual([expect.stringMatching(/running$/)]);
    stream.emit({ type: 'session.team_updated', session_id: 'leader', team: { active: 0, total: 0 },
      agents: [], removed: [child.session_id], team_clocks: [{ turn_id: 'turn-1', worked_ms: 0 }] });
    expect(screen.queryByRole('button', { name: /^—A1/ })).not.toBeInTheDocument();
  });
});
