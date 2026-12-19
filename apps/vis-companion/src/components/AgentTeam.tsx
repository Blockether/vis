import {
  type CSSProperties,
  type ReactNode,
  useCallback,
  useContext,
  useMemo,
  useId,
  useSyncExternalStore,
} from 'react';
import agentsSchema from '../../../../contract/schema/agents.json';
import { mergeAgents, type GatewayClient } from '../lib/gateway';
import type { Subagent, TeamClock, TranscriptIteration, TranscriptTurn } from '../lib/types';
import { councilLine, councilMarkdown, escapeMarkdown, leadLine } from '../lib/council-markdown';
import { answerMarkdown, outlineStatus } from '../lib/transcript-outline';
import { SessionEventsContext } from '../lib/session-events';
import { useChunkDisclosure } from '../lib/chunk-hold';
import { useClock } from '../lib/clock';
import { axisLabel, axisMarks, formatDuration as formatAgentTime } from '../lib/time-axis';
export { axisMarks, formatAgentTime };
import { InlineMarkdown, Markdown } from './ChatContent';
import { ChevronIcon, MARK_NUDGE, TimelineIcon } from './icons';
import { Button } from '@/components/ui/button';
import { Tooltip } from '@/components/ui/tooltip';
import { CollapsibleContent } from '@/components/ui/collapsible';

/** The roles of the agents contract, in its order. A role is a label: it sets no limit. */
export const ROLES: readonly { const: string; title: string }[] = agentsSchema.$defs.role.oneOf;

// The mark of an agent without a role, in its row. An older agent can have no role.
const NO_ROLE = '—';

// The ROLE column fits the longest role word of the contract, so all teams line up.
const ROLE_WIDTH = Math.max(NO_ROLE.length, ...ROLES.map((role) => role.const.length));

// The ink of each contract role. A role that the Companion does not know reads like no role.
const ROLE_INK: ReadonlyMap<string, string> = new Map([
  ['research', 'text-role-research'],
  ['implement', 'text-role-implement'],
  ['verify', 'text-role-verify'],
]);

/** The role word of an agent, with its ink. The views write the word in capitals. */
export function agentRole(agent: Subagent): { text: string; ink: string } {
  const role = agent.role?.trim() || NO_ROLE;
  return { text: role, ink: ROLE_INK.get(role) ?? 'text-dialog-hint' };
}

export const isLive = (agent: Subagent) => ['queued', 'running'].includes(agent.status);

/** A `waiting` or `blocked` task did not start: it has no session to open yet. */
export const hasStarted = (agent: Subagent) => agent.status !== 'waiting' && agent.status !== 'blocked';

/**
 * The tasks in the `after` of a task that did not start, which did not complete: a task id such
 * as `a2`. An id without a row of its parent stays, because nothing shows that it completed.
 */
export function waitsFor(agent: Subagent, agents: readonly Subagent[]): string[] {
  return (agent.after ?? []).filter(
    (id) => !agents.some((other) => other.parent_id === agent.parent_id && other.id === id && other.status === 'completed'),
  );
}

/** Why a task did not start, like `waiting for a2`, or undefined for a task that started. */
export function waitLine(agent: Subagent, agents: readonly Subagent[]): string | undefined {
  if (hasStarted(agent)) return undefined;
  const ids = waitsFor(agent, agents).join(', ');
  if (!ids) return END_REASON[agent.status];
  return agent.status === 'waiting' ? `waiting for ${ids}` : `${ids} did not complete`;
}

/** The agents of one team in spawn order: by `created_at`, then in the order of the gateway. */
export function spawnOrder(agents: readonly Subagent[]): Subagent[] {
  return agents
    .map((agent, index) => ({ agent, index }))
    .sort((a, b) => (a.agent.created_at ?? 0) - (b.agent.created_at ?? 0) || a.index - b.index)
    .map(({ agent }) => agent);
}

/** The name of an agent for people: its title, else `AN`, its place in the spawn order of its team. */
export function agentLabel(agent: Subagent, agents: readonly Subagent[]): string {
  if (agent.title?.trim()) return agent.title.trim();
  const team = spawnOrder(agents.filter((other) => other.team_id === agent.team_id));
  return `A${team.findIndex((other) => other.session_id === agent.session_id) + 1}`;
}

/**
 * The status word of an agent, with the theme ink that agrees with it: `waiting`, `queued`,
 * `running`, `done`, `failed`, `cancelled` or `blocked`. The views write the word in capitals.
 * `waiting` and `blocked` tasks did not start: a task in their `after` did not complete yet, or
 * never will. A cancelled task is `cancelled`, in the warning ink. A failed verdict and a
 * spent budget are both `failed`; the update of the row tells which. A question to its leader
 * is no status: the leader answers it, not a person.
 */
export function agentStatus(agent: Subagent): { text: string; ink: string } {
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

// The end that `failed` hides, for an agent without a result.
const END_REASON: Partial<Record<Subagent['status'], string>> = {
  budget_limited: 'out of budget',
  waiting: 'waits for earlier tasks',
  blocked: 'an earlier task did not complete',
};

// The start of the current task: the spawn, or the last resume.
function startOf(agent: Subagent): number | undefined {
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
export function agentTime(agent: Subagent, now: number): number | undefined {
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
 * leader also reads, else its latest Activity line, else the lead line of its task. After
 * its task: its result, else the reason of its end. One line of inline Markdown: a note, a
 * result and a task keep their marks, and plain text is escaped.
 */
export function agentUpdate(agent: Subagent, agents: readonly Subagent[] = []): string | undefined {
  const plain = (text: string | undefined) => text === undefined ? undefined : escapeMarkdown(text);
  if (!hasStarted(agent)) return plain(waitLine(agent, agents));
  if (!isLive(agent)) return agent.result == null ? plain(END_REASON[agent.status]) : councilLine(agent.result);
  if (agent.note != null) return councilLine(agent.note);
  return agent.activity == null ? leadLine(agent.task) || undefined : escapeMarkdown(agent.activity);
}

const marks = (values: readonly (number | null | undefined)[]) => values.filter((mark): mark is number => typeof mark === 'number');

/**
 * The time of a team in ms at `now`, from its stored clock: the work that ended, plus the work
 * that runs now. The store joins the work of the agents, so this reads no agent row. Undefined
 * without a clock.
 */
export function teamClockTime(clock: TeamClock | undefined, now: number): number | undefined {
  if (!clock) return undefined;
  return clock.worked_ms + (clock.busy_started_at === undefined ? 0 : Math.max(0, now - clock.busy_started_at));
}

/** The clock of several docked teams: the one with the longest time at `now`. Undefined without a clock. */
export function longestClock(clocks: readonly (TeamClock | undefined)[], now: number): TeamClock | undefined {
  let longest: TeamClock | undefined;
  for (const clock of clocks) {
    if (clock && (!longest || teamClockTime(clock, now)! > teamClockTime(longest, now)!)) longest = clock;
  }
  return longest;
}

// The dot of a status word on the team line, in the ink of that word.
const STATUS_DOT: Record<string, string> = {
  waiting: 'bg-dialog-hint',
  queued: 'bg-dialog-hint',
  running: 'bg-accent-ink',
  done: 'bg-ok-ink',
  failed: 'bg-err-ink',
  cancelled: 'bg-warn',
  blocked: 'bg-err-ink',
};

// The most dots on a team line. `+N more` counts the other agents.
const MAX_DOTS = 3;

/**
 * One status dot for each agent of a team in spawn order: three at most, then `+N more` (user decision).
 * A dot has no text, so its bottom stands on the baseline; it rises by half a cap less half its size, so it
 * centers on `TEAM` and the time. Centering on the line box put it low. An even size keeps a whole pixel.
 */
function StatusDots({ agents }: { agents: readonly Subagent[] }) {
  if (agents.length === 0) return null;
  const rows = spawnOrder(agents);
  // An ended team needs no dots: each row shows its own status (user decision). Only a failure is
  // worth the line, as words in the failed ink.
  if (!rows.some((agent) => isLive(agent) || !hasStarted(agent))) {
    const failed = rows.filter((agent) => ['failed', 'cancelled'].includes(agentStatus(agent).text)).length;
    return failed ? <span className="whitespace-nowrap text-err-ink" data-team-failed>{failed} failed</span> : null;
  }
  const rest = rows.length - MAX_DOTS;
  return (
    <span className="flex shrink-0 items-baseline gap-(--layout-compact)" data-team-dots>
      <span role="img" aria-label={rows.map((agent) => `${agentLabel(agent, rows)} ${agentStatus(agent).text}`).join(', ')} className="flex translate-y-[calc(0.1875rem_-_0.5cap)] items-center gap-(--layout-xs)">
        {rows.slice(0, MAX_DOTS).map((agent) => (
          <span key={agent.session_id} className={`size-1.5 rounded-full ${STATUS_DOT[agentStatus(agent).text]}`} />
        ))}
      </span>
      {rest > 0 && <span aria-hidden="true" className="whitespace-nowrap text-dialog-hint">+{rest} more</span>}
    </span>
  );
}

/**
 * A team on one line: a status dot for each agent, `TEAM ●●● +2 more`, then its time at the right, like the time of a
 * digest row. `action` stands after the time, at the end of the line. `labelId` names the word and the time `${labelId}-team` and `${labelId}-time`, so a control can
 * take them as its name.
 */
export function TeamLine({ agents, clock, action, labelId }: { agents: readonly Subagent[]; clock?: TeamClock; action?: ReactNode; labelId?: string }) {
  const now = useClock(clock?.busy_started_at !== undefined);
  const time = teamClockTime(clock, now);
  return (
    <span className="flex min-w-0 flex-1 items-center gap-x-(--layout-md) sm:min-h-5" data-team-line>
      <span className="flex min-w-0 flex-1 flex-wrap items-baseline gap-x-(--layout-md) max-sm:flex-nowrap">
        <span id={labelId && `${labelId}-team`} className="emphasis-strong casing-heading text-white">team</span>
        <StatusDots agents={agents} />
      </span>
      {time !== undefined && (
        <span id={labelId && `${labelId}-time`} className="shrink-0 whitespace-nowrap text-dialog-hint figures-table" data-team-time>
          {formatAgentTime(time)}
        </span>
      )}
      {action}
    </span>
  );
}

/**
 * Whether the team of `agents` has a timeline to show: two agents or more, or one agent beside
 * its leader, with a time to draw.
 */
export function hasTimeline(agents: readonly Subagent[], leader?: LeaderLane): boolean {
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
  /** The ended turn stopped: an interrupt or a cancel. */
  isCancelled?: boolean;
}

// The newest line of a leader: the answer once its turn ended, else the prose of its newest step.
// Prose is Markdown, so the note shows it without its markers.
function leaderNote(iterations: readonly TranscriptIteration[], isEnded: boolean): string | undefined {
  for (let index = iterations.length - 1; index >= 0; index -= 1) {
    const step = iterations[index];
    const text = (isEnded && step.answer?.trim()) || (step.presentation_content
      ? answerMarkdown(step.presentation_content)
      : step.assistant_prose?.trim());
    if (text) return councilLine(text) || undefined;
  }
  return undefined;
}

// The start of each form of a step. A live form carries its own start. A stored form does not:
// the forms of a step ran one after another and ended when the step was written, at its `created_at`.
function formStarts(iteration: TranscriptIteration): (number | undefined)[] {
  const forms = iteration.forms ?? [];
  const written = typeof iteration.created_at === 'number' ? iteration.created_at : undefined;
  let end = written;
  const starts: (number | undefined)[] = new Array(forms.length);
  for (let index = forms.length - 1; index >= 0; index -= 1) {
    const { started_at: at, duration_ms: duration } = forms[index];
    end = end != null && typeof duration === 'number' ? end - duration : undefined;
    starts[index] = typeof at === 'number' ? at : end;
  }
  return starts;
}

/**
 * The leader lane of a turn. A recorded wait starts in its form and lasts for its recorded
 * duration, or to now if it is still active. A form without wait evidence counts as work.
 */
export function leaderLane(
  start: number | null | undefined,
  end: number | null | undefined,
  given: readonly TranscriptIteration[] | null = [],
): LeaderLane | undefined {
  if (start == null) return undefined;
  // A turn row or a story may carry no step list at all.
  const iterations = given ?? [];
  const waits: Span[] = [];
  for (const iteration of iterations) {
    const starts = formStarts(iteration);
    (iteration.forms ?? []).forEach((form, index) => {
      const at = starts[index];
      if (at === undefined) return;
      for (const row of form.activity?.rows ?? []) {
        if (row.operation !== 'council.wait') continue;
        if (typeof row.duration_ms === 'number') waits.push({ start: at, end: at + row.duration_ms });
        else if (end == null && row.state === 'running') waits.push({ start: at });
      }
    });
  }
  return { start, end: end ?? undefined, waits: waits.sort((a, b) => a.start - b.start), note: leaderNote(iterations, end != null) };
}

/**
 * The leader lane of a stored turn. Undefined when the turn gives no start or no end. A stored step
 * has no answer: the answer of the turn is its first prose block, and it is the note of the leader.
 */
export function storedLeaderLane(turn: TranscriptTurn): LeaderLane | undefined {
  const start = turn.created_at;
  const end = turn.completed_at ?? (start != null && turn.duration_ms != null ? start + turn.duration_ms : undefined);
  const lane = end == null ? undefined : leaderLane(start, end, turn.iterations);
  if (!lane) return undefined;
  const answer = turn.content?.find((block) => block.type === 'prose' && block.markdown?.trim())?.markdown;
  const note = (answer && leadLine(answer)) || lane.note;
  // The transcript outline reads the same stored state: a stopped turn is cancelled, not failed.
  const outcome = outlineStatus(turn.status, turn.prior_outcome);
  return {
    ...lane,
    note,
    ...(outcome === 'failed' ? { isFailed: true } : {}),
    ...(outcome === 'cancelled' ? { isCancelled: true } : {}),
  };
}

/**
 * The time of the chart of a team, in epoch ms: from the first task or the start of the leader,
 * to now while anything works, else to the last end. A resumed agent counts from its first
 * earlier run, else from its resume, so a spawn without a run does not push the current work to
 * the end of the axis.
 */
export function chartSpan(rows: readonly Subagent[], now: number, leader?: LeaderLane): Required<Span> | undefined {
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

const shareOf = ({ start, end }: Required<Span>) => (at: number) => Math.min(1, Math.max(0, (at - start) / (end - start)));

/**
 * The bars of each agent on the chart of its team, by session id, in time order. Each earlier run
 * has a bar in the ink of its status. After a failed run, a failed dashed line goes to the next
 * start, so the time when the agent was down stays visible. The current task goes from its start
 * to its end, or to now while it runs. A queued agent waits from its spawn to the end of the
 * chart. An agent without the marks of its task has no bar for it.
 */
export function agentBars(rows: readonly Subagent[], now: number, leader?: LeaderLane): Map<string, AgentBar[]> {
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
export const agentKey = (agent: Subagent, index: number) => agent.id?.toUpperCase() ?? `A${index + 1}`;
const LEADER_KEY = 'L';
/** The role word of the leader and its ink, in the team chart and the header path. */
export const LEADER_ROLE = 'leader';
export const LEADER_INK = 'text-role-leader';
const LEADER_TIME_WIDTH = '59m 59s (waited 59m 59s)'.length;

/** The status word of a leader with its ink: running while its turn runs, then done, cancelled after a stop, or failed after an error. */
export function leaderStatus(leader: LeaderLane): { text: string; ink: string } {
  const status = leader.end == null ? 'running' : leader.isCancelled ? 'cancelled' : leader.isFailed ? 'failed' : 'completed';
  return agentStatus({ status } as Subagent);
}

// The time of a leader in ms, and the part of it in which it waited for its agents.
function leaderTimes(leader: LeaderLane, now: number): { waited: number; total: number } {
  const waited = leaderParts(leader, now).reduce((sum, part) => sum + (part.isWaiting ? part.end - part.start : 0), 0);
  return { waited, total: Math.max(0, (leader.end ?? now) - leader.start) };
}

// The time of a leader, then the part of it that it waited for its agents.
const leaderWaited = ({ waited }: { waited: number }) => `(waited ${formatAgentTime(waited)})`;
const leaderTime = (times: { waited: number; total: number }) =>
  `${formatAgentTime(times.total)}${times.waited > 0 ? ` ${leaderWaited(times)}` : ''}`;

// The bar ink of each status word.
const BAR_INK: Record<string, string> = {
  running: 'bg-accent-ink',
  done: 'bg-ok-ink',
  failed: 'bg-err-ink',
  cancelled: 'bg-warn',
};

// The status word of a row on a wide screen, in capitals and in its ink, such as DONE or FAILED.
function StatusWord({ status }: { status: { text: string; ink: string } }) {
  return <span className={`whitespace-nowrap casing-heading ${status.ink}`}>{status.text}</span>;
}

// The lines of a team row on a phone: the TITLE on the left, then ROLE, STATUS and TIME on the
// right; the UPDATE below takes the whole width.
const PHONE_ROW = 'grid w-full min-w-0 grid-cols-[minmax(0,1fr)_auto_auto] items-baseline gap-x-(--layout-md) py-(--layout-xs) text-left';

// The columns of a team on a wide screen: ROLE, TITLE, then the NOTE, or the time bar while the
// timeline shows, then TIME and STATUS. Gaps part the columns, not rules.
// TIME fits `59m 59s`, or the leader time with its wait, and STATUS fits `cancelled`, so a ticking time never moves a column. TITLE takes at most a third
// of the row; a longer title wraps. A wide row carries the frame's own inset, so its hover fills
// the frame and its text lines up with the team line.
const WIDE_ROW = 'grid w-full min-w-0 grid-cols-[var(--role)_min(var(--title),32%)_minmax(0,1fr)_var(--time)_9ch] items-baseline gap-x-(--layout-md) px-(--layout-md)';

// The widths of the columns, in `ch` of the monospace font. ROLE is the same for every team. TITLE
// fits the team: its heading is the least width, and the bold title gets one more `ch`. TIME fits
// `59m 59s (waited 59m 59s)` when a leader row shows, so it keeps one width while its clock ticks.
function columnWidths(rows: readonly Subagent[], leader?: LeaderLane): CSSProperties {
  const widest = (least: string, words: string[]) => Math.max(least.length, ...words.map((word) => word.length));
  return {
    '--role': `${Math.max(leader ? LEADER_ROLE.length : 0, ROLE_WIDTH)}ch`,
    '--title': `${widest('title', rows.map((agent) => agentLabel(agent, rows))) + 1}ch`,
    '--time': `${leader ? LEADER_TIME_WIDTH : 7}ch`,
  } as CSSProperties;
}

// The columns of the chart of a team: the KEY of each lane, its time BAR, its TIME and its
// STATUS. The legend under the chart gives each KEY its ROLE, TITLE and the NOTE of its row. A phone
// keeps TIME at `59m 59s` so the bars keep their room; the legend gives the wait of the leader.
const CHART_TIME = 'max-sm:[--time:7ch]';
const CHART_ROW = `grid w-full min-w-0 grid-cols-[var(--key)_minmax(0,1fr)_var(--time)_9ch] items-baseline gap-x-(--layout-md) px-(--layout-md) ${CHART_TIME}`;
// On a phone the leader note takes its own line. Agent titles stay on one line with their keys.
const LEGEND_ROW = 'grid w-full min-w-0 grid-cols-[var(--key)_var(--role)_minmax(0,1fr)] max-sm:py-(--layout-hairline) sm:grid-cols-[var(--key)_var(--role)_min(var(--title),32%)_minmax(0,1fr)] items-baseline gap-x-(--layout-md) px-(--layout-md)';
const LEGEND_NOTE = 'min-w-0 max-sm:hidden';

// The bar column of a chart row: the inset of the row, the KEY and one gap on the left; one gap,
// TIME, one gap, STATUS and the inset on the right. The grid lines stand there behind the bars.
const BAR_COLUMN: CSSProperties = { left: 'calc(1.5rem + var(--key))', right: 'calc(2.25rem + var(--time) + 7ch)' };

// The time axis above the bars: a label at each mark.
function AxisLabels({ total }: { total: number }) {
  return axisMarks(total).map((at, index) => (
    <span key={at} className={`absolute top-0 ${index === 0 ? '' : '-translate-x-1/2'}`} style={{ left: `${(at / total) * 100}%` }}>
      {axisLabel(at)}
    </span>
  ));
}

// A faint line at each mark of the axis, through every lane of the chart.
function GridLines({ total }: { total: number }) {
  return (
    <span aria-hidden className="pointer-events-none absolute inset-y-0" style={BAR_COLUMN}>
      {axisMarks(total).map((at) => (
        <span key={at} className="absolute inset-y-0 w-px bg-edge" style={{ left: `${(at / total) * 100}%` }} />
      ))}
    </span>
  );
}

// One part of a lane: a solid bar for work, a dashed line for a wait. The time after a failed run is
// a failed dashed line.
function LanePart({ bar, ink }: { bar: AgentBar; ink: string }) {
  const wait = bar.status === 'failed' ? 'border-err-ink' : 'border-dialog-hint';
  return (
    <span
      className={`absolute ${bar.isWaiting ? `inset-y-1/2 border-t border-dashed ${wait}` : `inset-y-0 ${ink}`}`}
      style={{ left: `${bar.start * 100}%`, width: `max(2px, ${(bar.end - bar.start) * 100}%)` }}
    />
  );
}

// The task of an agent in the note of its row: Markdown, like the Task part of its sheet.
function taskNote(task: string): ReactNode {
  return task.trim() ? <Markdown compact hardBreaks>{councilMarkdown(task)}</Markdown> : null;
}

interface TableProps {
  rows: readonly Subagent[];
  now: number;
  onSelect: (sid: string) => void;
  /** Show the time bars of the team instead of the notes. */
  isTimeline?: boolean;
  /** The leader turn, drawn as the first lane of the chart. */
  leader?: LeaderLane;
}

// The note of a row: one line of inline Markdown (see `agentUpdate`).
function RowNote({ children }: { children?: string }) {
  return children ? <InlineMarkdown>{children}</InlineMarkdown> : null;
}

// The table of one team. A row opens the session of its agent; a task that did not start has no
// session yet, so its row is disabled. A wide screen shows the note of
// each agent beside its title. The time bars of the team on one axis show on every screen.
// The table shows the leader only with a note: its time and status alone tell nothing that the
// session does not show (user decision). The chart always draws its lane.
function AgentTable(props: TableProps) {
  const isWide = useWide();
  if (props.isTimeline && hasTimeline(props.rows, props.leader)) return <TeamChart {...props} />;
  const table = { ...props, leader: props.leader?.note ? props.leader : undefined };
  return isWide ? <WideAgentTable {...table} /> : <PhoneAgentTable {...table} />;
}

// The end of the first line of a phone row: the status, then the time last.
function PhoneEnd({ status, time }: { status: { text: string; ink: string }; time?: string }) {
  return (
    <span className="order-3 flex items-baseline justify-end gap-(--layout-gap) whitespace-nowrap" data-phone-end>
      {time && <span className="order-last text-dialog-hint figures-table">{time}</span>}
      <span className={`casing-heading ${status.ink}`}>{status.text}</span>
    </span>
  );
}

// The leader row on a phone, in the shape of an agent row. It opens nothing: the leader is this session.
function PhoneLeaderRow({ leader, now }: { leader: LeaderLane; now: number }) {
  const times = leaderTimes(leader, now);
  const status = leaderStatus(leader);
  return (
    <li className={PHONE_ROW} data-leader-row data-hover-note-frame>
      <span className={`order-2 emphasis-strong casing-heading ${LEADER_INK}`}>{LEADER_ROLE}</span>
      {leader.note && (
        <Tooltip className="order-1 min-w-0" content={<RowNote>{leader.note}</RowNote>}>
          <span className="line-clamp-2 text-dialog-hint [overflow-wrap:anywhere]"><RowNote>{leader.note}</RowNote></span>
        </Tooltip>
      )}
      <PhoneEnd status={status} time={leaderTime(times)} />
    </li>
  );
}

function PhoneAgentTable({ rows, now, onSelect, leader }: TableProps) {
  return (
    <ul style={columnWidths(rows, leader)}>
      {leader && <PhoneLeaderRow leader={leader} now={now} />}
      {rows.map((agent) => {
        const role = agentRole(agent);
        const status = agentStatus(agent);
        const update = agentUpdate(agent, rows);
        const time = agentTime(agent, now);
        return (
          <li key={agent.session_id}>
            <Button
              type="button"
              data-agent-row={agent.session_id}
              disabled={!hasStarted(agent)}
              onClick={() => onSelect(agent.session_id)}
              variant="agent-row"
              size="sm"
              className={PHONE_ROW}
            >
              <span className={`order-2 casing-heading ${role.ink}`}>{role.text}</span>
              <Tooltip className="order-1 min-w-0" content={taskNote(agent.task)}>
                <span className="emphasis-strong [overflow-wrap:anywhere] group-enabled:group-hover:underline">{agentLabel(agent, rows)}</span>
              </Tooltip>
              {update && (
                <Tooltip className="order-5 col-span-3 min-w-0" content={<RowNote>{update}</RowNote>}>
                  <span className="line-clamp-2 text-dialog-hint [overflow-wrap:anywhere]"><RowNote>{update}</RowNote></span>
                </Tooltip>
              )}
              <PhoneEnd status={status} time={time === undefined ? undefined : formatAgentTime(time)} />
            </Button>
          </li>
        );
      })}
    </ul>
  );
}

function WideAgentTable(props: TableProps) {
  const { rows, now, onSelect, leader } = props;
  return (
    <div style={columnWidths(rows, leader)}>
      <ul>
        {leader && <WideLeaderRow leader={leader} now={now} />}
        {rows.map((agent) => {
          const role = agentRole(agent);
          const status = agentStatus(agent);
          const update = agentUpdate(agent, rows);
          const time = agentTime(agent, now);
          return (
            <li key={agent.session_id}>
              <Button
                type="button"
                data-agent-row={agent.session_id}
                disabled={!hasStarted(agent)}
                onClick={() => onSelect(agent.session_id)}
                variant="agent-row"
                className={WIDE_ROW}
              >
                <span className={`casing-heading ${role.ink}`}>{role.text}</span>
                <Tooltip className="min-w-0" content={taskNote(agent.task)}>
                  <span className="emphasis-strong [overflow-wrap:anywhere] group-enabled:group-hover:underline">{agentLabel(agent, rows)}</span>
                </Tooltip>
                <Tooltip className="min-w-0" content={update && <RowNote>{update}</RowNote>}>
                  <span className="line-clamp-1 [overflow-wrap:anywhere] text-dialog-hint"><RowNote>{update}</RowNote></span>
                </Tooltip>
                <span className="whitespace-nowrap text-right text-dialog-hint figures-table">{time === undefined ? '' : formatAgentTime(time)}</span>
                <StatusWord status={status} />
              </Button>
            </li>
          );
        })}
      </ul>
    </div>
  );
}

// The leader row on a wide screen, in the columns of an agent row: no title, so its newest line takes the title cell too, its
// time with the part that it waited for its agents, and its status. It opens nothing: the leader is this session.
function WideLeaderRow({ leader, now }: { leader: LeaderLane; now: number }) {
  const times = leaderTimes(leader, now);
  return (
    <li className={`py-(--layout-xs) ${WIDE_ROW}`} data-leader-row data-hover-note-frame>
      <span className={`emphasis-strong casing-heading ${LEADER_INK}`}>{LEADER_ROLE}</span>
      <Tooltip className="col-span-2 min-w-0" content={leader.note && <RowNote>{leader.note}</RowNote>}>
        <span className="line-clamp-1 [overflow-wrap:anywhere] text-dialog-hint"><RowNote>{leader.note}</RowNote></span>
      </Tooltip>
      <span className="whitespace-nowrap text-right text-dialog-hint figures-table">{leaderTime(times)}</span>
      <StatusWord status={leaderStatus(leader)} />
    </li>
  );
}

// The chart of a team: the time axis, the lane of the leader, then one lane for each agent in
// spawn order, on one scale. A lane shows only its key; the legend under the rule gives each key
// its role and title. An agent lane opens the sheet of its agent. Its rows carry their own inset,
// so on a phone it cancels the inset of the frame.
function TeamChart({ rows, now, onSelect, leader }: TableProps) {
  const span = chartSpan(rows, now, leader);
  if (!span) return null;
  const total = span.end - span.start;
  const share = shareOf(span);
  const bars = agentBars(rows, now, leader);
  const parts = leader ? leaderParts(leader, now) : [];
  const times = leader ? leaderTimes(leader, now) : { waited: 0, total: 0 };
  const keys = rows.map(agentKey);
  const widths = {
    ...columnWidths(rows, leader),
    '--key': `${Math.max(2, ...keys.map((key) => key.length))}ch`,
  } as CSSProperties;
  return (
    <div style={widths} className="-mx-(--layout-md) pb-(--layout-xs) sm:mx-0" data-team-chart>
      <div aria-hidden className={`pt-(--layout-xs) text-dialog-hint ${CHART_ROW}`}>
        <span />
        <span className="relative h-[calc(1lh+0.25rem)] border-b border-edge"><AxisLabels total={total} /></span>
        <span />
      </div>
      <div className={`relative ${CHART_TIME}`}>
        <GridLines total={total} />
        <ul aria-label="Timeline">
          {leader && (
            <li className={`py-(--layout-xs) ${CHART_ROW}`} data-leader-lane>
              <span className={`emphasis-strong ${LEADER_INK}`}>{LEADER_KEY}<span className="sr-only"> {LEADER_ROLE}</span></span>
              <span aria-hidden className="relative h-2 self-center">
                {parts.map((part) => (
                  <LanePart key={part.start} bar={{ start: share(part.start), end: share(part.end), isWaiting: part.isWaiting }} ink="bg-white" />
                ))}
              </span>
              <span className="whitespace-nowrap text-right text-dialog-hint figures-table">
                {formatAgentTime(times.total)}
                {times.waited > 0 && <span className="max-sm:hidden"> {leaderWaited(times)}</span>}
              </span>
              <StatusWord status={leaderStatus(leader)} />
            </li>
          )}
          {rows.map((agent, index) => {
            const role = agentRole(agent);
            const status = agentStatus(agent);
            const time = agentTime(agent, now);
            const parts = bars.get(agent.session_id) ?? [];
            return (
              <li key={agent.session_id}>
                <Button
                  type="button"
                  data-agent-row={agent.session_id}
                  disabled={!hasStarted(agent)}
                  onClick={() => onSelect(agent.session_id)}
                  variant="agent-row"
                  className={CHART_ROW}
                >
                  <span className={`group-enabled:group-hover:underline ${role.ink}`}>
                    {keys[index]}
                    <span className="sr-only"> {agentLabel(agent, rows)}</span>
                  </span>
                  <span aria-hidden className="relative h-2 self-center">
                    {parts.map((part) => (
                      <LanePart key={`${part.start}-${part.isWaiting}`} bar={part} ink={BAR_INK[part.status ?? status.text]} />
                    ))}
                  </span>
                  <span className="whitespace-nowrap text-right text-dialog-hint figures-table">{time === undefined ? '' : formatAgentTime(time)}</span>
                  <StatusWord status={status} />
                </Button>
              </li>
            );
          })}
        </ul>
      </div>
      <ul aria-label="Legend" className="pt-(--layout-sm)">
        {leader && (
          <li className={LEGEND_ROW} data-hover-note-frame>
            <span className={`emphasis-strong ${LEADER_INK}`}>{LEADER_KEY}</span>
            <span className={`emphasis-strong casing-heading ${LEADER_INK}`}>{LEADER_ROLE}</span>
            {times.waited > 0 && <span className="whitespace-nowrap text-dialog-hint sm:hidden">{leaderWaited(times)}</span>}
            <Tooltip className="col-span-full min-w-0 sm:col-span-2" content={leader.note && <RowNote>{leader.note}</RowNote>}>
              <span className="line-clamp-1 [overflow-wrap:anywhere] text-dialog-hint"><RowNote>{leader.note}</RowNote></span>
            </Tooltip>
          </li>
        )}
        {rows.map((agent, index) => {
          const role = agentRole(agent);
          const update = agentUpdate(agent, rows);
          return (
            <li key={agent.session_id} className={LEGEND_ROW} data-hover-note-frame>
              <span className={role.ink}>{keys[index]}</span>
              <span className={`casing-heading ${role.ink}`}>{role.text}</span>
              <Tooltip className="min-w-0" content={taskNote(agent.task)}>
                <span className="emphasis-strong [overflow-wrap:anywhere]">{agentLabel(agent, rows)}</span>
              </Tooltip>
              <Tooltip className={LEGEND_NOTE} content={update && <RowNote>{update}</RowNote>}>
                <span className="line-clamp-1 [overflow-wrap:anywhere] text-dialog-hint"><RowNote>{update}</RowNote></span>
              </Tooltip>
            </li>
          );
        })}
      </ul>
    </div>
  );
}

/** The props of a team block. */
export interface TeamProps {
  agents: readonly Subagent[];
  onOpen: (sid: string) => void;
  /** The leader turn of the team, for the first row of its table and the first lane of its chart. */
  leader?: LeaderLane;
  /** The stored clock of the team, for the time of its team line. */
  clock?: TeamClock;
}

/**
 * The subagents of one turn: the team line with its time, then the row of the leader when it has a note, then one row for each agent in spawn order. An agent
 * row opens the session of its agent; the leader row opens nothing. The dock shows the table without the line. A subagent never asks a person: its
 * leader answers it, so a row has no question and no control for one. In the transcript the team starts folded to its line (user decision);
 * the line opens the table, and Timeline opens it with the time bars.
 */
export function TurnAgents({ agents, onOpen, leader, clock, placement = 'transcript', isTimeline }: TeamProps & {
  /** The dock above the composer while the team works, or the turn of the transcript after. */
  placement?: 'dock' | 'transcript';
  /** The dock owns the timeline switch of its teams; the transcript owns its own. */
  isTimeline?: boolean;
}) {
  const [isOwnTimeline, setOwnTimeline] = useChunkDisclosure('team-timeline');
  const [isOpen, setOpen] = useChunkDisclosure('team-open');
  const body = useId();
  const line = useId();
  const now = useClock(agents.some((agent) => agent.status === 'running') || (leader != null && leader.end == null));
  if (agents.length === 0) return null;
  const rows = spawnOrder(agents);
  const table = <AgentTable rows={rows} now={now} onSelect={onOpen} isTimeline={isTimeline ?? isOwnTimeline} leader={leader} />;
  const isTimelineOn = isOpen && isOwnTimeline;
  // A folded team shows no Timeline control: it is a choice of the open table (user decision).
  const toggle = isOpen && hasTimeline(rows, leader) ? (
    <Button
      variant="team-timeline"
      aria-label="Timeline"
      title="Timeline"
      aria-pressed={isTimelineOn}
      onClick={() => {
        setOwnTimeline(!isTimelineOn);
        if (!isTimelineOn) setOpen(true);
      }}
    >
      <TimelineIcon className="size-3.5" />
    </Button>
  ) : undefined;
  return placement === 'transcript' ? (
    <section
      aria-label="Subagents"
      // The same 16px gap as between a note and its digest row, above and below the team. No frame: the
      // line reads like a digest row, and the open table hangs under its word.
      className="my-(--layout-lg) face-app type-team text-white"
      data-transcript-part
    >
      {/* The fold control lies under the whole line, so the timeline control can stand inside it. */}
      <div className="relative flex min-w-0 items-baseline gap-(--layout-gap) py-(--layout-xs)">
        <Button
          type="button"
          aria-expanded={isOpen}
          aria-controls={body}
          aria-labelledby={`${line}-team ${line}-time`}
          onClick={() => setOpen((value) => !value)}
          variant="team-fold"
        />
        <span className="pointer-events-none relative flex min-w-0 flex-1 items-baseline gap-(--layout-gap)">
          <ChevronIcon open={isOpen} className={`size-3 shrink-0 text-dialog-hint ${MARK_NUDGE}`} />
          <TeamLine agents={rows} clock={clock} action={toggle} labelId={line} />
        </span>
      </div>
      {/* Rows start under `TEAM`: past the chevron and its gap, less the own inset of a wide row. A phone
          chart cancels the inset on the left only; on the right it ends with the line. */}
      <CollapsibleContent id={body} open={isOpen} className="pl-(--layout-xl) sm:pl-(--layout-sm) [&_[data-team-chart]]:mr-0">
        {table}
      </CollapsibleContent>
    </section>
  ) : table;
}

/**
 * The team rows that the transcript turns hold: each turn has the agents that worked in it. An
 * agent that a later turn pinged stands in two turns; it is one row here, the newest.
 */
export function storedAgents(turns: readonly TranscriptTurn[]): Subagent[] {
  return [...new Map(turns.flatMap((turn) => turn.agents ?? []).map((agent) => [agent.session_id, agent])).values()];
}

/** The team clocks that the transcript turns hold, by leader turn. */
export function storedClocks(turns: readonly TranscriptTurn[]): ReadonlyMap<string, TeamClock> {
  return new Map(turns.flatMap((turn): [string, TeamClock][] => (turn.team_clock ? [[turn.turn_id, turn.team_clock]] : [])));
}

/** The leader turns in which the agent worked, oldest first. A row without `turn_ids` worked only in the turn that started it. */
export function turnsOf(agent: Subagent): readonly string[] {
  return agent.turn_ids?.length ? agent.turn_ids : [agent.team_id];
}

/** The leader turn of the agent's current task: the last turn that started or pinged it. */
export function currentTurn(agent: Subagent): string {
  return turnsOf(agent).at(-1) ?? agent.team_id;
}

/** The session's subagents grouped by each turn in which they worked: the turn that started them and each turn that pinged them. */
export function agentsByTurn(agents: readonly Subagent[]): ReadonlyMap<string, Subagent[]> {
  const byTurn = new Map<string, Subagent[]>();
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
export function dockTeams(agents: readonly Subagent[], sid: string, runningTurnId?: string | null): Subagent[][] {
  const teams = new Map<string, Subagent[]>();
  for (const agent of agents) {
    if (agent.parent_id === sid) teams.set(currentTurn(agent), [...(teams.get(currentTurn(agent)) ?? []), agent]);
  }
  return [...teams.entries()]
    .filter(([id, team]) => id === runningTurnId || team.some(isLive))
    .map(([, team]) => team);
}

/** No agents: one value, so a default argument keeps its identity. */
const NO_AGENTS: readonly Subagent[] = [];

/** No clocks: one value, so a default argument keeps its identity. */
const NO_CLOCKS: ReadonlyMap<string, TeamClock> = new Map();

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
  stored: readonly Subagent[] = NO_AGENTS,
  storedTimes: ReadonlyMap<string, TeamClock> = NO_CLOCKS,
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
