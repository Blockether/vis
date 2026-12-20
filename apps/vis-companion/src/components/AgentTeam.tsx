import { type CSSProperties, type ReactNode, useId } from 'react';
import type { Subagent, TeamClock } from '../lib/types';
import { councilMarkdown } from '../lib/council-markdown';
import { useChunkDisclosure } from '../lib/chunk-hold';
import { useClock } from '../lib/clock';
import { axisLabel, axisMarks, formatDuration as formatAgentTime } from '../lib/time-axis';
import { InlineMarkdown, Markdown } from './ChatContent';
import { ChevronIcon, MARK_NUDGE, TimelineIcon } from './icons';
import { Button } from '@/components/ui/button';
import { Tooltip } from '@/components/ui/tooltip';
import { CollapsibleContent } from '@/components/ui/collapsible';
import {
  LEADER_INK,
  LEADER_ROLE,
  NO_ROLE,
  ROLES,
  spawnOrder,
  isLive,
  hasStarted,
  agentStatus,
  agentLabel,
  teamClockTime,
  type LeaderLane,
  leaderParts,
  type AgentBar,
  useWide,
  hasTimeline,
  leaderStatus,
  agentRole,
  agentUpdate,
  agentTime,
  chartSpan,
  shareOf,
  agentBars,
  agentKey,
} from './agent-team';
export type { Span, LeaderLane, AgentBar } from './agent-team';

// The ROLE column fits the longest role word of the contract, so all teams line up.
const ROLE_WIDTH = Math.max(NO_ROLE.length, ...ROLES.map((role) => role.const.length));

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
          <span key={agent.session_id} className={`size-1.5 ${STATUS_DOT[agentStatus(agent).text]}`} />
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
const LEADER_KEY = 'L';

const LEADER_TIME_WIDTH = '59m 59s (waited 59m 59s)'.length;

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
      <CollapsibleContent id={body} open={isOpen} className="pl-(--layout-indent) [&_[data-team-chart]]:mr-0">
        {table}
      </CollapsibleContent>
    </section>
  ) : table;
}
