import { useCallback, useContext, useMemo, useSyncExternalStore } from 'react';
import agentsSchema from '../../../../contract/schema/agents.json';
import { mergeAgents, type GatewayClient } from '../lib/gateway';
import type { AgentsAgent, AgentsTeamClock } from '../lib/wire.generated';
import type { HeldStep, HeldTurn } from '../lib/types';
import { councilLine, escapeMarkdown, leadLine } from '../lib/council-markdown';
import { answerMarkdown, outlineStatus } from '../lib/transcript-outline';
import { SessionEventsContext } from '../lib/session-events';
import { axisMarks, formatDuration as formatAgentTime } from '../lib/time-axis';

export { axisMarks, formatAgentTime };

/** The roles of the agents contract, in its order. A role is a label: it sets no limit. */
export const ROLES: readonly { const: string; title: string }[] = agentsSchema.$defs.role.oneOf;

// The mark of an agent without a role, in its row. An older agent can have no role.
export const NO_ROLE = '—';

// The ink of each contract role. A role that the Companion does not know reads like no role.
const ROLE_INK: ReadonlyMap<string, string> = new Map([
  ['research', 'text-role-research'],
  ['implement', 'text-role-implement'],
  ['verify', 'text-role-verify'],
]);

/** The role word of an agent, with its ink. The views write the word in capitals. */
export function agentRole(agent: AgentsAgent): { text: string; ink: string } {
  const role = agent.role?.trim() || NO_ROLE;
  return { text: role, ink: ROLE_INK.get(role) ?? 'text-dialog-hint' };
}

export const isLive = (agent: AgentsAgent) => ['queued', 'running'].includes(agent.status);

/** A `waiting` or `blocked` task did not start: it has no session to open yet. */
export const hasStarted = (agent: AgentsAgent) => agent.status !== 'waiting' && agent.status !== 'blocked';

/**
 * The tasks in the `after` of a task that did not start, which did not complete: a task id such
 * as `a2`. An id without a row of its parent stays, because nothing shows that it completed.
 */
export function waitsFor(agent: AgentsAgent, agents: readonly AgentsAgent[]): string[] {
  return (agent.after ?? []).filter(
    (id) => !agents.some((other) => other.parent_id === agent.parent_id && other.id === id && other.status === 'completed'),
  );
}

/** Why a task did not start, like `waiting for a2`, or undefined for a task that started. */
export function waitLine(agent: AgentsAgent, agents: readonly AgentsAgent[]): string | undefined {
  if (hasStarted(agent)) return undefined;
  const ids = waitsFor(agent, agents).join(', ');
  if (!ids) return END_REASON[agent.status];
  return agent.status === 'waiting' ? `waiting for ${ids}` : `${ids} did not complete`;
}

/** The agents of one team in spawn order: by `created_at`, then in the order of the gateway. */
export function spawnOrder(agents: readonly AgentsAgent[]): AgentsAgent[] {
  return agents
    .map((agent, index) => ({ agent, index }))
    .sort((a, b) => (a.agent.created_at ?? 0) - (b.agent.created_at ?? 0) || a.index - b.index)
    .map(({ agent }) => agent);
}

/**
 * The name of an agent for people: its title, else its task id in capitals, the same as its key.
 * A child from before task ids gets `AN`, its place in the spawn order of its team.
 */
export function agentLabel(agent: AgentsAgent, agents: readonly AgentsAgent[]): string {
  if (agent.title?.trim()) return agent.title.trim();
  const team = spawnOrder(agents.filter((other) => other.team_id === agent.team_id));
  return agentKey(agent, team.findIndex((other) => other.session_id === agent.session_id));
}

/** The name beside the key of an agent: its title, else its role word. It never repeats a number. */
export function nameBesideKey(agent: AgentsAgent): string {
  return agent.title?.trim() || agent.role?.trim() || '';
}

/**
 * The status word of an agent, with the theme ink that agrees with it: `waiting`, `queued`,
 * `running`, `done`, `failed`, `cancelled` or `blocked`. The views write the word in capitals.
 * `waiting` and `blocked` tasks did not start: a task in their `after` did not complete yet, or
 * never will. A cancelled task is `cancelled`, in the warning ink. A failed verdict is
 * `failed`. A question to its leader is no status: the leader answers it, not a person.
 */
export function agentStatus(agent: AgentsAgent): { text: string; ink: string } {
  switch (agent.status) {
    case 'waiting':
      return { text: 'waiting', ink: 'text-dialog-hint' };
    case 'blocked':
      return { text: 'blocked', ink: 'text-err-ink' };
    case 'queued':
      return { text: 'queued', ink: 'text-dialog-hint' };
    case 'running':
      return { text: 'running', ink: 'text-accent-ink' };
    case 'completed':
      if (agent.outcome === 'failed') return { text: 'failed', ink: 'text-err-ink' };
      return { text: 'done', ink: 'text-ok-ink' };
    case 'cancelled':
      return { text: 'cancelled', ink: 'text-warn' };
    default:
      return { text: 'failed', ink: 'text-err-ink' };
  }
}

// Why a task did not start, for an agent without a result.
const END_REASON: Partial<Record<AgentsAgent['status'], string>> = {
  waiting: 'waits for earlier tasks',
  blocked: 'an earlier task did not complete',
};

// The start of the current task: the spawn, or the last resume.
function startOf(agent: AgentsAgent): number | undefined {
  const marks = [agent.created_at, agent.resumed_at].filter((mark): mark is number => typeof mark === 'number');
  return marks.length ? Math.max(...marks) : undefined;
}

/**
 * The time of an agent in ms. The store keeps the time of the tasks that ended (`worked_ms`) and
 * the start of the work that runs now (`busy_started_at`), so this adds only the time from that start
 * to now, as for a team clock. An agent that does not work shows the stored time only, so the
 * time stops. A gateway from before `worked_ms` gives the time of the current task only.
 * Undefined while queued without earlier work.
 */
export function agentTime(agent: AgentsAgent, now: number): number | undefined {
  const worked = agent.worked_ms ?? 0;
  if (typeof agent.busy_started_at === 'number') return worked + Math.max(0, now - agent.busy_started_at);
  if (worked > 0) return worked;
  const start = startOf(agent);
  if (agent.worked_ms !== undefined || start === undefined) return undefined;
  if (agent.status === 'running') return Math.max(0, now - start);
  if (agent.status === 'queued' || agent.finished_at == null) return undefined;
  return Math.max(0, agent.finished_at - start);
}

/**
 * The update of a row. While the agent works: its newest progress note, the note that its
 * leader also reads, else the lead line of its task. An Activity line, such as a raw command, is
 * never a note. After its task: its result, else the reason of its end. One line of inline
 * Markdown: a note, a result and a task keep their marks, and plain text is escaped.
 */
export function agentUpdate(agent: AgentsAgent, agents: readonly AgentsAgent[] = []): string | undefined {
  const plain = (text: string | undefined) => text === undefined ? undefined : escapeMarkdown(text);
  if (!hasStarted(agent)) return plain(waitLine(agent, agents));
  if (!isLive(agent)) return agent.result == null ? plain(END_REASON[agent.status]) : councilLine(agent.result);
  if (agent.note != null) return councilLine(agent.note);
  return leadLine(agent.task) || undefined;
}

const marks = (values: readonly (number | null | undefined)[]) => values.filter((mark): mark is number => typeof mark === 'number');

/**
 * The time of a team in ms at `now`, from its stored clock: the work that ended, plus the work
 * that runs now. The store joins the work of the agents, so this reads no agent row. Undefined
 * without a clock.
 */
export function teamClockTime(clock: AgentsTeamClock | undefined, now: number): number | undefined {
  if (!clock) return undefined;
  return clock.worked_ms + (clock.busy_started_at === undefined ? 0 : Math.max(0, now - clock.busy_started_at));
}

/** The clock of several docked teams: the one with the longest time at `now`. Undefined without a clock. */
export function longestClock(clocks: readonly (AgentsTeamClock | undefined)[], now: number): AgentsTeamClock | undefined {
  let longest: AgentsTeamClock | undefined;
  for (const clock of clocks) {
    if (clock && (!longest || teamClockTime(clock, now)! > teamClockTime(longest, now)!)) longest = clock;
  }
  return longest;
}

/**
 * Whether the team of `agents` has a timeline to show: two agents or more, or one agent beside
 * its leader, with a time to draw.
 */
export function hasTimeline(agents: readonly AgentsAgent[], leader?: LeaderLane): boolean {
  return (agents.length > 1 || (agents.length > 0 && leader != null)) && !!chartSpan(agents, Date.now(), leader);
}

// A wide screen: the `sm` width of the theme. A row there shows the note of its agent beside its
// title.
const WIDE = '(min-width: 640px)';

export function useWide(): boolean {
  return useSyncExternalStore(
    (change) => {
      const query = window.matchMedia(WIDE);
      query.addEventListener?.('change', change);
      return () => query.removeEventListener?.('change', change);
    },
    () => window.matchMedia(WIDE).matches,
    () => false,
  );
}

/** A time in epoch ms. An open end runs to now. */
export interface Span {
  start: number;
  end?: number;
}

/** The leader turn of a team: its own time, the steps in which it waited for its agents, and its newest line. */
export interface LeaderLane extends Span {
  waits: readonly Span[];
  note?: string;
  /** The ended turn failed: an error. */
  isFailed?: boolean;
  /** A person or a leader stopped the ended turn. */
  isCancelled?: boolean;
  /** The gateway stopped before the turn ended. */
  isInterrupted?: boolean;
}

// The newest line of a leader: the prose of its newest step.
// Prose is Markdown, so the note shows it without its markers.
function leaderNote(steps: readonly HeldStep[]): string | undefined {
  for (let index = steps.length - 1; index >= 0; index -= 1) {
    const step = steps[index];
    const text = step.presentation_content
      ? answerMarkdown(step.presentation_content)
      : step.assistant_prose?.trim();
    if (text) return councilLine(text) || undefined;
  }
  return undefined;
}

// The start of each block of a step. A block without its own start is placed from the end of the
// step: the blocks of a step run one after another, and the last one ends with the step.
function blockStarts(step: HeldStep): (number | undefined)[] {
  const { blocks, started_at: started, duration_ms: took } = step;
  let end = started != null && took != null ? started + took : undefined;
  const starts: (number | undefined)[] = new Array(blocks.length);
  for (let index = blocks.length - 1; index >= 0; index -= 1) {
    const { started_at: at, duration_ms: duration } = blocks[index];
    end = end != null && duration != null ? end - duration : undefined;
    starts[index] = at ?? end;
  }
  return starts;
}

/**
 * The leader lane of a turn. A recorded wait starts in its block and lasts for its recorded
 * duration, or to now if it is still active. A block without wait evidence counts as work.
 */
export function leaderLane(
  start: number | null | undefined,
  end: number | null | undefined,
  given: readonly HeldStep[] | null = [],
): LeaderLane | undefined {
  if (start == null) return undefined;
  // A story may carry no step list at all.
  const steps = given ?? [];
  const waits: Span[] = [];
  for (const step of steps) {
    const starts = blockStarts(step);
    step.blocks.forEach((block, index) => {
      const at = starts[index];
      if (at === undefined) return;
      for (const row of block.activity?.rows ?? []) {
        if (row.operation !== 'council.wait') continue;
        if (typeof row.duration_ms === 'number') waits.push({ start: at, end: at + row.duration_ms });
        else if (end == null && block.status === 'running' && row.state === 'running') waits.push({ start: at });
      }
    });
  }
  return { start, end: end ?? undefined, waits: waits.sort((a, b) => a.start - b.start), note: leaderNote(steps) };
}

/**
 * The leader lane of a stored turn. Undefined when the turn gives no start or no end. The answer of
 * the turn is its first prose block, and it is the note of the leader.
 */
export function storedLeaderLane(
  turn: Pick<HeldTurn, 'created_at' | 'duration_ms' | 'content' | 'status' | 'prior_outcome'>
    & { steps?: HeldStep[] },
): LeaderLane | undefined {
  const start = turn.created_at;
  const end = start != null && turn.duration_ms != null ? start + turn.duration_ms : undefined;
  const lane = end == null ? undefined : leaderLane(start, end, turn.steps ?? []);
  if (!lane) return undefined;
  const answer = turn.content?.filter((block) => block.type === 'prose').find((block) => block.markdown.trim())?.markdown;
  const note = (answer && leadLine(answer)) || lane.note;
  // The transcript outline reads the same stored state: a stopped turn is cancelled, not failed.
  const outcome = outlineStatus(turn.status, turn.prior_outcome);
  return {
    ...lane,
    note,
    ...(outcome === 'failed' ? { isFailed: true } : {}),
    ...(outcome === 'cancelled' ? { isCancelled: true } : {}),
    ...(outcome === 'interrupted' ? { isInterrupted: true } : {}),
  };
}

/**
 * The time of the chart of a team, in epoch ms: from the first task or the start of the leader,
 * to now while anything works, else to the last end. A resumed agent counts from its first
 * earlier run, else from its resume, so a spawn without a run does not push the current work to
 * the end of the axis.
 */
export function chartSpan(rows: readonly AgentsAgent[], now: number, leader?: LeaderLane): Required<Span> | undefined {
  const starts = marks([
    ...rows.map((agent) => agent.runs?.[0]?.start ?? (agent.status === 'queued' ? agent.created_at : startOf(agent))),
    leader?.start,
  ]);
  if (starts.length === 0) return undefined;
  const start = Math.min(...starts);
  const ends = marks([...rows.map((agent) => agent.finished_at), leader?.end]);
  const isWorking = rows.some(isLive) || (leader != null && leader.end == null);
  const end = isWorking ? Math.max(now, ...ends) : ends.length ? Math.max(...ends) : undefined;
  return end != null && end > start ? { start, end } : undefined;
}

/**
 * Where a part of a lane stands on the chart: its start and end, from 0 to 1. `status` is the
 * status word of an earlier run, or `failed` for the time between a failed run and the next start.
 */
export interface AgentBar {
  start: number;
  end: number;
  isWaiting: boolean;
  status?: string;
}

export const shareOf = ({ start, end }: Required<Span>) => (at: number) => Math.min(1, Math.max(0, (at - start) / (end - start)));

/**
 * The bars of each agent on the chart of its team, by session id, in time order. Each earlier run
 * has a bar in the ink of its status. After a failed run, a failed dashed line goes to the next
 * start, so the time when the agent was down stays visible. The current task goes from its start
 * to its end, or to now while it runs. A queued agent waits from its spawn to the end of the
 * chart. An agent without the marks of its task has no bar for it.
 */
export function agentBars(rows: readonly AgentsAgent[], now: number, leader?: LeaderLane): Map<string, AgentBar[]> {
  const bars = new Map<string, AgentBar[]>();
  const span = chartSpan(rows, now, leader);
  if (!span) return bars;
  const share = shareOf(span);
  for (const agent of rows) {
    const parts: AgentBar[] = [];
    const start = agent.status === 'queued' ? agent.created_at : startOf(agent);
    const end = agent.status === 'queued' ? span.end : agent.status === 'running' ? now : agent.finished_at;
    const runs = agent.runs ?? [];
    runs.forEach((run, index) => {
      const status = agentStatus({ ...agent, status: run.status, outcome: run.outcome }).text;
      parts.push({ start: share(run.start), end: share(run.end), isWaiting: false, status });
      const next = runs[index + 1]?.start ?? start;
      if (status === 'failed' && next != null && next > run.end) {
        parts.push({ start: share(run.end), end: share(next), isWaiting: true, status });
      }
    });
    if (start != null && end != null) {
      parts.push({ start: share(start), end: share(end), isWaiting: agent.status === 'queued' });
    }
    if (parts.length) bars.set(agent.session_id, parts);
  }
  return bars;
}

/**
 * The parts of a leader lane in epoch ms, in time order: its work, and its waits for its agents.
 * A wait is cut to the time of the lane, and an overlap counts once.
 */
export function leaderParts(leader: LeaderLane, now: number): { start: number; end: number; isWaiting: boolean }[] {
  const end = leader.end ?? now;
  const parts: { start: number; end: number; isWaiting: boolean }[] = [];
  let at = leader.start;
  for (const wait of leader.waits) {
    const from = Math.max(at, wait.start);
    const to = Math.min(end, wait.end ?? now);
    if (to <= from) continue;
    if (from > at) parts.push({ start: at, end: from, isWaiting: false });
    parts.push({ start: from, end: to, isWaiting: true });
    at = to;
  }
  if (end > at) parts.push({ start: at, end, isWaiting: false });
  return parts;
}

/**
 * The key of an agent on the chart: its task id in capitals, so task `a5` is `A5` in every team of
 * its parent. A child from before task ids gets its place in the spawn order. The leader is `L`.
 */
export const agentKey = (agent: AgentsAgent, index: number) => agent.id?.toUpperCase() ?? `A${index + 1}`;

/**
 * The status word of a leader with its ink: running while its turn runs, then done, cancelled by a
 * person or a leader, stopped with the gateway, or failed after an error.
 */
export function leaderStatus(leader: LeaderLane): { text: string; ink: string } {
  if (leader.end != null && leader.isInterrupted) return { text: 'stopped', ink: 'text-warn' };
  const status = leader.end == null ? 'running' : leader.isCancelled ? 'cancelled' : leader.isFailed ? 'failed' : 'completed';
  return agentStatus({ status } as AgentsAgent);
}

/**
 * The team rows that the transcript turns hold: each turn has the agents that worked in it. An
 * agent that a later turn pinged stands in two turns; it is one row here, the newest.
 */
export function storedAgents(turns: readonly HeldTurn[]): AgentsAgent[] {
  return [...new Map(turns.flatMap((turn) => turn.agents ?? []).map((agent) => [agent.session_id, agent])).values()];
}

/** The team clocks that the transcript turns hold, by leader turn. */
export function storedClocks(turns: readonly HeldTurn[]): ReadonlyMap<string, AgentsTeamClock> {
  return new Map(turns.flatMap((turn): [string, AgentsTeamClock][] => (turn.team_clock ? [[turn.turn_id, turn.team_clock]] : [])));
}

/** The leader turns in which the agent worked, oldest first. A row without `turn_ids` worked only in the turn that started it. */
export function turnsOf(agent: AgentsAgent): readonly string[] {
  return agent.turn_ids?.length ? agent.turn_ids : [agent.team_id];
}

/** The leader turn of the agent's current task: the last turn that started or pinged it. */
export function currentTurn(agent: AgentsAgent): string {
  return turnsOf(agent).at(-1) ?? agent.team_id;
}

/** The session's subagents grouped by each turn in which they worked: the turn that started them and each turn that pinged them. */
export function agentsByTurn(agents: readonly AgentsAgent[]): ReadonlyMap<string, AgentsAgent[]> {
  const byTurn = new Map<string, AgentsAgent[]>();
  for (const agent of agents) {
    for (const turn of turnsOf(agent)) byTurn.set(turn, [...(byTurn.get(turn) ?? []), agent]);
  }
  return byTurn;
}

/**
 * The teams of `sid` in the dock, keyed by the turn of their current task (`currentTurn`): the
 * team of the running turn, also the agents that it pinged, and each team that still has a queued
 * or running agent after its turn ended. Spawn order.
 */
export function dockTeams(agents: readonly AgentsAgent[], sid: string, runningTurnId?: string | null): AgentsAgent[][] {
  const teams = new Map<string, AgentsAgent[]>();
  for (const agent of agents) {
    if (agent.parent_id === sid) teams.set(currentTurn(agent), [...(teams.get(currentTurn(agent)) ?? []), agent]);
  }
  return [...teams.entries()]
    .filter(([id, team]) => id === runningTurnId || team.some(isLive))
    .map(([, team]) => team);
}

/** No agents: one value, so a default argument keeps its identity. */
const NO_AGENTS: readonly AgentsAgent[] = [];

/** No clocks: one value, so a default argument keeps its identity. */
const NO_CLOCKS: ReadonlyMap<string, AgentsTeamClock> = new Map();

const NO_SUBSCRIPTION = () => () => {};

/**
 * One reader for a session's subagents. It reads nothing from the gateway. The
 * `session.detail` frame of each stream connect gives the whole team of `sid`, and each
 * `session.team_updated` after it changes rows; the session hub keeps both. Before the first
 * detail frame, the last team that this device knew stands in. The rows of the transcript turns
 * (`stored`) are under them, so a team of an older turn still shows. A newer source replaces
 * the row of an older one. `clocks` has the stored clock of each team by leader turn: the clocks
 * of the transcript turns (`storedTimes`), then the clocks of the stream over them. The row of a
 * child that the stream reported as deleted shows from no source.
 */
export function useAgentTeam(
  client: GatewayClient,
  sid: string,
  stored: readonly AgentsAgent[] = NO_AGENTS,
  storedTimes: ReadonlyMap<string, AgentsTeamClock> = NO_CLOCKS,
) {
  const hub = useContext(SessionEventsContext);
  const subscribe = useCallback(
    (changed: () => void) => (hub ? hub.subscribeTeam(sid, changed) : NO_SUBSCRIPTION()),
    [hub, sid],
  );
  const streamed = useSyncExternalStore(subscribe, () => hub?.team(sid));
  const streamedClocks = useSyncExternalStore(subscribe, () => hub?.teamClocks(sid));
  const clocks = useMemo(() => {
    if (streamedClocks?.size) return new Map([...storedTimes, ...streamedClocks]);
    if (streamed) return storedTimes;
    // Before the first detail frame, the clocks of the last visit stand in, so the time shows
    // with the team. A transcript clock with as much work is as new, and stays.
    const cached = client.cachedTeamClocks?.(sid);
    if (!cached?.length) return storedTimes;
    const merged = new Map(storedTimes);
    for (const clock of cached) {
      if ((merged.get(clock.turn_id)?.worked_ms ?? -1) < clock.worked_ms) merged.set(clock.turn_id, clock);
    }
    return merged;
  }, [client, sid, storedTimes, streamed, streamedClocks]);
  const gone = useSyncExternalStore(subscribe, () => hub?.teamGone(sid));
  const current = useMemo(() => {
    const kept = gone?.size ? stored.filter((row) => !gone.has(row.session_id)) : stored;
    // The stream rows are newer than the transcript rows. The cached rows of an earlier visit are older.
    if (streamed) {
      if (!streamed.length || !kept.length) return streamed.length ? streamed : kept;
      return mergeAgents(kept, streamed);
    }
    const cached = client.cachedAgents?.(sid);
    return cached?.length ? mergeAgents(cached, kept) : kept;
  }, [client, sid, stored, streamed, gone]);
  // A person stops subagents only through their leader: the stop of a leader turn also stops them.
  return { agents: current, clocks };
}

/** The role word of the leader and its ink, in the team chart and the header path. */
export const LEADER_ROLE = 'leader';
export const LEADER_INK = 'text-role-leader';
