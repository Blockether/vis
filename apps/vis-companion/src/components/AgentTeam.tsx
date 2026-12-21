import { useTranscriptFold } from '../lib/transcript-fold';
import { TimeLabel } from './ui/time-label';
import { JustifiedProse } from './JustifiedProse';
import { IconText } from './ui/icon-text';
import { TeamArrows, TeamView } from './team-view';
import { stageGraph, stageLayout } from './team-stages';
import { ArrowUpRight, Clock, Eye, Hourglass, LoaderCircle, Lock, Search, User, Users, Workflow, Wrench } from 'lucide-react';
import { type ComponentType, type CSSProperties, type ReactNode, useContext, useId, useState, useLayoutEffect, useRef, useMemo } from 'react';
import type { Subagent, TeamClock } from '../lib/types';
import { councilMarkdown } from '../lib/council-markdown';
import { useChunkDisclosure } from '../lib/chunk-hold';
import { useClock } from '../lib/clock';
import { axisLabel, axisMarks, formatDuration as formatAgentTime } from '../lib/time-axis';
import { InlineMarkdown, Markdown } from './ChatContent';
import { ChevronIcon, CircleCheckIcon, CircleSlashIcon, CircleXIcon, MARK_NUDGE, TimelineIcon } from './icons';
import { Button } from '@/components/ui/button';
import { Tooltip } from '@/components/ui/tooltip';
import { CollapsibleContent, CollapsibleTrigger } from '@/components/ui/collapsible';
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

function TeamProgress({ agents }: { agents: readonly Subagent[] }) {
  const states = spawnOrder(agents).map(agent => agentStatus(agent).text);
  const done = states.filter(state => state === 'done').length;
  return <span className="flex items-center gap-(--layout-gap) text-dialog-hint">
    <span className="flex gap-(--layout-hairline)" aria-hidden="true">
      {states.slice(0, 10).map((state, index) =>
        <span key={index} className={`h-1 w-3 ${STATUS_DOT[state]}`} />)}
    </span>
    <span className={done === states.length ? 'text-ok-ink' : ''}>{done}/{states.length} done</span>
  </span>;
}

const stateIcons: Record<string, ComponentType<{ className?: string }>> = {
  done: CircleCheckIcon, running: LoaderCircle, failed: CircleXIcon, cancelled: CircleSlashIcon, blocked: Lock, queued: Clock,
};

function StateIcon({ state }: { state: string }) {
  const Icon = stateIcons[state] ?? Hourglass;
  return <Icon aria-hidden="true" className={state === 'running' ? 'size-3.5 motion-safe:animate-spin' : 'size-3.5'} />;
}

function MixProgress({ agents }: { agents: readonly Subagent[] }) {
  const states = agents.map(agentStatus);
  return (
    <span className="flex items-center gap-(--layout-md) figures-table">
      {[...new Map(states.map(status => [status.text, status])).values()].map(({ text, ink }) => (
        <IconText key={text} data-count-pair title={text} className={ink}>
          <StateIcon state={text} />
          {states.filter(status => status.text === text).length}
          <span className="sr-only"> {text}</span>
        </IconText>
      ))}
    </span>
  );
}

export function useTeamStages() {
  const [open, setOpen] = useChunkDisclosure('team-stages');
  return { id: useId(), open, setOpen };
}

type StageControl = ReturnType<typeof useTeamStages>;

export function TeamDigest({ agents, open, body, onToggle, dock, clock, stages }: {
  stages: StageControl;
  clock?: TeamClock;
  dock?: boolean;
  agents: readonly Subagent[];
  open: boolean;
  body: string;
  onToggle: () => void;
}) {
  const label = useId();
  const tally = useId();
  const hasGraph = useContext(TeamArrows) === 'stages' && agents.some(agent => agent.after?.length);
  const expanded = open && stages.open;
  const now = useClock(clock?.busy_started_at !== undefined);
  const time = teamClockTime(clock, now);
  return (
    <div data-digest-row data-team-line className={`@container/team relative isolate flex ${dock ? '-mx-(--layout-md) px-(--layout-md) box-content h-[calc(var(--layout-header)-2*var(--layout-pixel))]' : 'py-(--layout-fixed-7) mouse:py-(--layout-fixed-5)'} min-w-0 items-center gap-x-(--layout-gap) ${dock && open ? 'border-b border-edge-strong' : ''}`}>
      {!dock && open && <span aria-hidden="true" className="pointer-events-none absolute left-(--layout-indent) right-0 bottom-0 border-b border-edge-strong" />}
      <CollapsibleTrigger variant="chronology" size="lg" open={open} inlineChevron
        aria-controls={body} aria-labelledby={`${label} ${tally}`} data-step-digest
        onClick={() => {
          if (!open) stages.setOpen(false);
          onToggle();
        }}
        className="w-auto min-h-6 rhythm-trace after:absolute after:inset-0">
        <Users className="size-3.5 shrink-0 text-white" />
        <span id={label} className="text-code-duration">Team</span>
      </CollapsibleTrigger>
      {hasGraph && (
        <Button type="button" variant="plain" aria-label="Graph"
          data-disclosure-toggle aria-expanded={expanded} aria-controls={expanded ? stages.id : body}
          className="relative ml-auto inline-flex items-center gap-(--layout-xs) type-control-detail text-code-syntax-keyword hover:text-white aria-expanded:text-accent-ink"
          onClick={() => {
            stages.setOpen(!expanded);
            if (!open) onToggle();
          }}>
          <Workflow aria-hidden="true" className="size-3.5" />
          <span className="hidden @min-[18rem]/team:inline">Graph</span>
        </Button>
      )}
      <span id={tally} className={`pointer-events-none ${hasGraph ? 'border-l border-code-duration/40' : 'ml-auto'} flex items-center gap-(--layout-gap) pl-(--layout-sm) type-control-detail`}>
        <MixProgress agents={agents} />
        {time !== undefined && <TimeLabel clock divided={agents.length > 0} data-team-time>{formatAgentTime(time)}</TimeLabel>}
      </span>
    </div>
  );
}

export function TeamLine({ agents, clock, action, labelId }: { agents: readonly Subagent[]; clock?: TeamClock; action?: ReactNode; labelId?: string }) {
  const now = useClock(clock?.busy_started_at !== undefined);
  const view = useContext(TeamView);
  const time = teamClockTime(clock, now);
  return (
    <span className="flex min-w-0 flex-1 items-center gap-x-(--layout-md) sm:min-h-5" data-team-line>
      <span className="flex min-w-0 flex-1 flex-wrap items-baseline gap-x-(--layout-md) max-sm:flex-nowrap">
        <span id={labelId && `${labelId}-team`} className="emphasis-strong casing-heading text-white">team</span>
        {view === 'codex' || view === 'claude' ? (
          <span className="flex items-center gap-(--layout-gap) whitespace-nowrap figures-table text-dialog-hint">
            <span className={agents.every(a => agentStatus(a).text === 'done') ? 'text-ok-ink' : 'text-white'}>
              {agents.filter(a => agentStatus(a).text === 'done').length}/{agents.length} done
            </span>
            <StatusDots agents={agents} />
          </span>
        ) : view === 'original' ? <StatusDots agents={agents} /> : <TeamProgress agents={agents} />}
      </span>
      {time !== undefined && (
        <TimeLabel id={labelId && `${labelId}-time`} className="shrink-0 text-dialog-hint" data-team-time>
          {formatAgentTime(time)}
        </TimeLabel>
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
  stageControl: StageControl;
  dock?: boolean;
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
function FocusTable({ rows, leader, onSelect, now }: TableProps) {
  const active = rows.filter(agent => agentStatus(agent).text !== 'done');
  const done = rows.filter(agent => agentStatus(agent).text === 'done');
  return <div className="space-y-(--layout-sm) px-(--layout-md) py-(--layout-sm)">
    {leader?.note && <div className="flex items-baseline gap-(--layout-md)">
      <b className={LEADER_INK}>LEADER</b>
      <span className="min-w-0"><RowNote>{leader.note}</RowNote></span>
    </div>}
    {active.map(agent => {
      const time = agentTime(agent, now);
      return <Button variant="plain" nativeClick key={agent.session_id} disabled={!hasStarted(agent)} onClick={() => onSelect(agent.session_id)}
        className="grid w-full grid-cols-[auto_1fr_auto] items-baseline gap-x-(--layout-md) border-l border-accent-ink pl-(--layout-sm) text-left hover:bg-panel">
        <b>{agentLabel(agent, rows)}</b><StatusWord status={agentStatus(agent)}/>
        <TimeLabel className="text-dialog-hint">{time !== undefined && formatAgentTime(time)}</TimeLabel>
        <span className="col-span-full text-dialog-hint"><RowNote>{agentUpdate(agent, rows)}</RowNote></span>
      </Button>;
    })}
    {done.length > 0 && <details className="border-t border-edge-strong pt-(--layout-sm)">
      <summary className="cursor-pointer text-ok-ink">Done · {done.map(agent => agentLabel(agent, rows)).join(' · ')}</summary>
      {done.map(agent => <Button variant="plain" nativeClick key={agent.session_id} className="block w-full py-(--layout-xs) text-left" onClick={() => onSelect(agent.session_id)}>
        <b>{agentLabel(agent, rows)} </b><RowNote>{agentUpdate(agent, rows)}</RowNote>
      </Button>)}
    </details>}
  </div>;
}

function ActivityRows({ rows, leader, onSelect, now, tree }: TableProps & { tree: boolean }) {
  const note = leader?.note && (
    <div className="flex items-baseline gap-(--layout-gap) py-(--layout-xs)">
      <span className={`shrink-0 emphasis-strong casing-heading ${LEADER_INK}`}>{tree ? '✳ ' : ''}{LEADER_ROLE}</span>
      <span className="min-w-0 [overflow-wrap:anywhere]"><RowNote>{leader.note}</RowNote></span>
    </div>
  );
  return (
    <div className="py-(--layout-sm) sm:px-(--layout-md)">
      {tree && note}
      <ul className={tree ? 'ml-(--layout-xs)' : 'ml-(--layout-xs) border-l border-edge-strong pl-(--layout-md)'}>
        {rows.map((agent, index) => {
          const status = agentStatus(agent);
          const time = agentTime(agent, now);
          const done = status.text === 'done';
          const running = status.text === 'running';
          const update = agentUpdate(agent, rows);
          return (
            <li key={agent.session_id} className={tree ? 'relative pl-(--layout-indent)' : ''}>
              {tree && <span aria-hidden="true" className={`absolute left-0 top-0 w-3 border-l border-edge-strong ${index === rows.length - 1 ? 'h-3' : 'h-full'}`}>
                <span className="absolute top-3 left-0 w-3 border-t border-edge-strong" />
              </span>}
              <Button variant="agent-row" type="button" disabled={!hasStarted(agent)}
                data-agent-row={agent.session_id} onClick={() => onSelect(agent.session_id)}
                className="grid w-full grid-cols-[auto_minmax(0,1fr)_auto] items-baseline gap-x-(--layout-gap)">
                <span aria-hidden="true" className={status.ink}>
                  {done ? '✓' : running ? (tree ? '✳' : '◉') : '·'}
                </span>
                <span className="min-w-0 truncate group-enabled:group-hover:underline">
                  <span className={done ? 'text-dialog-hint' : 'emphasis-strong'}>{agentLabel(agent, rows)}</span>
                  {tree && <span className="ml-(--layout-sm) hidden text-dialog-hint sm:inline">{agentRole(agent).text}</span>}
                </span>
                <span className="flex items-baseline gap-(--layout-gap) whitespace-nowrap figures-table">
                  <span className={done && !tree ? 'sr-only' : status.ink}>{status.text}</span>
                  <TimeLabel className="text-dialog-hint">{time !== undefined && formatAgentTime(time)}</TimeLabel>
                </span>
                {update && (!done || tree) && (
                  <span className="col-start-2 col-end-4 line-clamp-1 min-w-0 text-dialog-hint [overflow-wrap:anywhere]">
                    <RowNote>{update}</RowNote>
                  </span>
                )}
              </Button>
            </li>
          );
        })}
      </ul>
      {!tree && note}
    </div>
  );
}

function dependencyTracks(rows: readonly Subagent[], fork: boolean) {
  const ends: number[] = [];
  return rows.flatMap((agent, target) => {
    const sources = rows.flatMap((source, i) =>
      i !== target && source.parent_id === agent.parent_id && source.id && agent.after?.includes(source.id) ? [i] : []);
    // A fork has one lane and one arrow per dependent task. Keep adjacent
    // forks in separate lanes when a task is both a destination and a source.
    let shared: number | undefined;
    if (fork && sources.length) {
      const first = Math.min(target, ...sources);
      const free = ends.findIndex(end => end < first);
      shared = free < 0 ? ends.length : free;
      ends[shared] = Math.max(target, ...sources);
    }
    return sources.map((source, i) => {
      const first = Math.min(source, target);
      const last = Math.max(source, target);
      const free = ends.findIndex(end => end <= first);
      const lane = shared ?? (free < 0 ? ends.length : free);
      if (!fork) ends[lane] = last;
      const offset = (i - (sources.length - 1) / 2) * Math.min(10, 20 / sources.length);
      return { source, target, first, last, lane, offset, primary: i === 0 };
    });
  });
}

function DependencyLines({ tracks, index, rows }: {
  tracks: ReturnType<typeof dependencyTracks>;
  index: number;
  rows: readonly Subagent[];
}) {
  const mode = useContext(TeamArrows);
  const fork = mode === 'fork';
  return tracks.map(({ source, target, first, last, lane, offset, primary }) => {
    if (index < first || index > last) return null;
    const end = index === target;
    const origin = index === source;
    const arrow = mode === 'flow' || fork ? end : origin;
    const elbow = fork && origin && !!rows[source].after?.length;
    const delta = end ? (fork ? 0 : offset) : elbow ? 14 : 0;
    const joint = `calc(var(--layout-compact) + var(--text-ui--line-height) / 2 + ${delta}px)`;
    const edge = mode === 'flow' ? `${rows[source].id}-${rows[target].id}` : `${rows[target].id}-${rows[source].id}`;
    return (
      <span key={edge} aria-hidden="true" className="pointer-events-none absolute inset-y-0 text-dialog-hint"
        style={{ left: lane * 10, right: elbow ? `-${agentKey(rows[source], source).length / 2}ch` : 6 }}>
        <span className="absolute left-0 border-l border-current"
          style={{ top: index === first ? joint : 0, bottom: index === last ? `calc(100% - ${joint})` : 0 }} />
        {(origin || (end && (!fork || primary))) && (
          <span className="absolute inset-x-0 border-t border-current" style={{ top: joint }}>
            {arrow ? (
              <svg data-edge={fork ? undefined : edge} data-arrow-to={rows[index].id}
                className="absolute right-0 -top-[4.5px]" width="6" height="8">
                <path d="M1 1L4 4L1 7" fill="none" stroke="currentColor" strokeWidth="1.5" />
              </svg>
            ) : elbow ? (
              <span className="absolute bottom-0 right-0 h-1.5 border-r border-current">
                <span data-edge={edge} className="absolute -right-[2.5px] top-0 size-1 bg-current" />
              </span>
            ) : <span data-edge={fork ? edge : undefined} className="absolute right-0 -top-[2.5px] size-1 bg-current" />}
          </span>
        )}
      </span>
    );
  });
}

function dependencyLayout(rows: readonly Subagent[], tracks: ReturnType<typeof dependencyTracks>, vertical: boolean) {
  // Rank from prerequisites so appending a dependent never moves earlier columns.
  const levels = rows.map(() => 0);
  for (let pass = 0; pass < rows.length; pass++) {
    let changed = false;
    for (const { source, target } of tracks) {
      if (levels[target] <= levels[source]) {
        levels[target] = levels[source] + 1;
        changed = true;
      }
    }
    if (!changed) break;
  }
  const depth = Math.max(...levels, 0);
  const slots = rows.map(() => 0);
  for (let level = 0; level <= depth; level++) {
    let next = 0;
    for (const [i, rank] of levels.entries()) {
      if (rank !== level) continue;
      const inputs = tracks.filter(edge => edge.target === i).map(edge => slots[edge.source]);
      const middle = inputs.length ? (Math.min(...inputs) + Math.max(...inputs)) / 2 : 0;
      slots[i] = Math.max(next, middle);
      next = slots[i] + 1;
    }
  }
  const breadth = Math.max(...slots, 0);
  const width = Math.max(300, vertical ? breadth * 82 + 60 : depth * 120 + 60);
  const height = vertical ? depth * 55 + 42 : breadth * 38 + 48;
  const points = rows.map((_, i) => vertical
    ? { x: 30 + slots[i] * 82, y: 21 + levels[i] * 55 }
    : { x: 30 + levels[i] * 120, y: 24 + slots[i] * 38 });
  return { width, height, points };
}

function DependencyMap({ rows, tracks, vertical }: {
  rows: readonly Subagent[];
  tracks: ReturnType<typeof dependencyTracks>;
  vertical: boolean;
}) {
  const [open, toggle] = useChunkDisclosure('team-dependencies');
  const body = useId();
  const { width, height, points } = dependencyLayout(rows, tracks, vertical);
  return (
    <div className="border-t border-edge">
      <CollapsibleTrigger variant="chronology" inlineChevron open={open} aria-controls={body}
        onClick={() => toggle(value => !value)}>
        Graph
      </CollapsibleTrigger>
      <CollapsibleContent id={body} open={open}>
      <div className="max-h-36 overflow-auto">
      <svg data-graph aria-hidden="true" className="mx-auto block text-dialog-hint" width={width} height={height}>
        {tracks.map(({ source, target }) => {
          const a = points[target];
          const b = points[source];
          const x = b.x + (vertical ? 0 : 17);
          const y = b.y + (vertical ? 13 : 0);
          const mid = vertical ? (a.y + b.y) / 2 : (a.x + b.x) / 2;
          const path = vertical
            ? `M${a.x} ${a.y - 11} C${a.x} ${mid} ${x} ${mid} ${x} ${y} m -4 5 l4 -5 4 5`
            : `M${a.x - 16} ${a.y} C${mid} ${a.y} ${mid} ${y} ${x} ${y} m 5 -4 l-5 4 5 4`;
          return <path key={target + '-' + source} data-link={target + '-' + source} d={path} fill="none" stroke="currentColor" strokeWidth="1.25" />;
        })}
        {rows.map((agent, i) => (
          <text key={agent.session_id} x={points[i].x} y={points[i].y} textAnchor="middle" dominantBaseline="central"
            fill="currentColor" className={`face-app type-detail emphasis-strong ${agentStatus(agent).ink}`}>
            {agentKey(agent, i)}
          </text>
        ))}
      </svg>
      </div>
      </CollapsibleContent>
    </div>
  );
}

function TeamProse({ text, className }: { text: string; className: string }) {
  return (
    <JustifiedProse className={`m-0 text-justify type-trace-detail [overflow-wrap:anywhere] ${className}`}>
      {/[*_`~\\[\]]/.test(text) ? <RowNote>{text}</RowNote> : text}
    </JustifiedProse>
  );
}

function TeamStages({ graph, highlight, active, sources }: {
  graph: ReturnType<typeof stageGraph>;
  highlight: (agent?: Subagent) => void;
  active?: Subagent;
  sources?: ReadonlySet<string>;
}) {
  const frame = useRef<HTMLDivElement>(null);
  const [available, setAvailable] = useState(0);
  useLayoutEffect(() => {
    const el = frame.current;
    if (!el) return;
    const measure = () => setAvailable(el.clientWidth);
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(el);
    return () => observer.disconnect();
  }, []);
  const { width, height, point, path } = stageLayout(graph, available);
  const nodes = graph.levels.flat();
  const upstream = (row: Subagent | undefined) =>
    active && row?.parent_id === active.parent_id && row.id && sources?.has(row.id);
  return (
    <div ref={frame} role="group" aria-label="Team stages" className="min-w-0 overflow-x-auto border-b border-edge-strong py-(--layout-sm) text-dialog-hint">
      <div className="relative mx-auto" style={{ width, height }}>
        <svg aria-hidden="true" width={width} height={height} className="pointer-events-none absolute inset-0" fill="none" stroke="currentColor">
          {nodes.map(target => {
            const row = target.agent;
            const kind = active && row === active ? 'direct'
              : upstream(row) ? 'indirect' : 'idle';
            return target.inputs.map((input, index) => (
              <path key={target.key + input.key} data-stage-edge={kind} d={path(input, target, index)}
                className={kind === 'idle' ? 'opacity-40' : 'text-role-research'}
                strokeWidth={kind === 'direct' ? 1.8 : 1.2} strokeDasharray={kind === 'indirect' ? '4 3' : undefined} />
            ));
          })}
        </svg>
        {nodes.map(node => {
          const { agent, label } = node;
          const { x, y } = point(node);
          const style = { left: x, top: y, transform: 'translate(-50%, -50%)' };
          if (!agent) return <span key={node.key} className="absolute" style={style}>{label}</span>;
          const status = agentStatus(agent);
          const after = agent.after?.length ? ', after ' + agent.after.join(', ').toUpperCase() : '';
          return (
            <Button style={style} key={node.key} type="button" variant="plain"
              className={`absolute inline-flex min-h-11 min-w-11 justify-center items-center gap-(--layout-xs) mouse:min-h-6 hover:underline focus-visible:underline ${active === agent ? 'underline' : active && !upstream(agent) ? 'opacity-60' : ''} ${status.ink}`}
              aria-label={label + ', ' + status.text + after}
              onPointerEnter={event => { if (event.pointerType !== 'touch') highlight(agent); }}
              onPointerLeave={event => { if (event.pointerType !== 'touch') highlight(); }}
              onFocus={() => highlight(agent)} onBlur={() => highlight()}
              onClick={() => highlight(agent)} onKeyDown={event => { if (event.key === 'Escape') highlight(); }}>
              <StateIcon state={status.text} />{label}
            </Button>
          );
        })}
      </div>
    </div>
  );
}

function AgentReply({ agent, label, onSelect, children }: {
  agent: Subagent;
  label: string;
  onSelect: TableProps['onSelect'];
  children: ReactNode;
}) {
  const [open, toggle] = useChunkDisclosure(`agent-reply-${agent.session_id}`);
  const body = useId();
  const preview = !isLive(agent) && !!agent.result?.trim();
  const action = `Open session for ${label}`;
  return (
    <>
      <Button variant="agent-row" type="button" disabled={!preview} data-agent-row={agent.session_id}
        aria-expanded={preview ? open : undefined} aria-controls={preview ? body : undefined}
        data-disclosure-toggle={preview || undefined} onClick={() => toggle(value => !value)}
        className="relative col-start-1 row-start-1 grid w-full min-w-0 grid-cols-[auto_minmax(0,1fr)] items-center gap-x-(--layout-gap) py-(--layout-compact) pl-(--layout-xl) enabled:hover:bg-transparent! disabled:opacity-100">
        {children}
        {preview && <ChevronIcon open={open} className="absolute left-0 size-3 text-dialog-hint group-hover:text-accent-ink" />}
      </Button>
      {hasStarted(agent) && (
        <span className="col-start-3 row-start-1 inline-flex items-center gap-(--layout-sm) self-center">
          <span role="separator" aria-orientation="vertical" className="h-3.5 border-l border-field-edge" />
          <Button variant="ghost" size="icon" aria-label={action} title={action}
            className="text-dialog-hint" onClick={() => onSelect(agent.session_id)}>
            <ArrowUpRight className="size-3.5" />
          </Button>
        </span>
      )}
      {preview && <div className="col-span-full row-start-2 min-w-0 px-(--layout-xl)">
        <CollapsibleContent id={body} open={open} className="pb-(--layout-sm)">
          {() => <TeamProse text={agentUpdate(agent) ?? ''} className="line-clamp-3 text-dialog-hint" />}
        </CollapsibleContent>
      </div>}
    </>
  );
}

const ROLE_ICONS = new Map([
  ['research', Search],
  ['implement', Wrench],
  ['verify', Eye],
]);

function AgentRoleIcon({ agent }: { agent: Subagent }) {
  const role = agentRole(agent);
  if (role.text === NO_ROLE) return null;
  const Icon = ROLE_ICONS.get(role.text) ?? User;
  return <>
    <span aria-hidden="true" className="h-3.5 shrink-0 border-l border-field-edge" />
    <span role="img" aria-label={role.text} className={role.ink}>
      <Icon aria-hidden="true" className="size-3" />
    </span>
  </>;
}

function stageSources(rows: readonly Subagent[], active: Subagent) {
  const siblings = new Map(rows.filter(row => row.parent_id === active.parent_id).map(row => [row.id, row]));
  const sources = new Set(active.after);
  // Set iteration visits newly added IDs once, even when paths overlap.
  for (const id of sources) {
    for (const input of siblings.get(id)?.after ?? []) sources.add(input);
  }
  return sources;
}

function TeamTree({ rows, leader, now, onSelect, dock, stageControl }: TableProps) {
  const mode = useContext(TeamArrows);
  const stages = useMemo(() => mode === 'stages' ? stageGraph(rows) : null, [mode, rows]);
  const [activeId, setActiveId] = useState<string>();
  const active = rows.find(row => row.session_id === activeId);
  const sources = active ? stageSources(rows, active) : undefined;
  const map = mode === 'horizontal' || mode === 'vertical';
  const lines = !map && mode !== 'stages';
  const tracks = mode === 'stages' ? [] : dependencyTracks(rows, mode === 'fork');
  const graph = map && tracks.length > 0 && <DependencyMap rows={rows} tracks={tracks} vertical={mode === 'vertical'} />;
  const gutter = 26 + Math.max(0, ...tracks.map(track => track.lane)) * 10;
  const bars = agentBars(rows, now, leader);
  const times = rows.map(agent => {
    const time = agentTime(agent, now);
    return time === undefined ? '' : formatAgentTime(time);
  });
  const timeWidth = Math.max(...times.map(time => time.length));
  return (
    <div className="pb-(--layout-sm)">
      {stages && stages.levels.length > 1 && (
        <CollapsibleContent id={stageControl.id} open={stageControl.open}>
          <TeamStages graph={stages} active={active} sources={sources} highlight={agent => setActiveId(agent?.session_id)} />
        </CollapsibleContent>
      )}
      {leader?.note && leader.end == null && (
        <TeamProse text={leader.note} className="py-(--layout-sm)" />
      )}
      {dock && graph}
      <ul data-disclosure-group className={lines ? 'ml-(--layout-sm)' : undefined}>
        {rows.map((agent, index) => {
          const status = agentStatus(agent);
          const running = status.text === 'running';
          const update = running && (agent.note || agent.activity) ? agentUpdate(agent, rows) : undefined;
          const highlight = active?.session_id === agent.session_id ? 'target'
            : active && active.parent_id === agent.parent_id && agent.id && sources?.has(agent.id) ? 'source' : undefined;
          return (
            <li key={agent.session_id} data-highlight={highlight}
              onPointerEnter={event => {
                if (mode === 'stages' && event.pointerType !== 'touch') setActiveId(agent.session_id);
              }}
              onPointerLeave={event => {
                if (mode === 'stages' && event.pointerType !== 'touch') setActiveId(undefined);
              }}
              className="relative grid grid-cols-[minmax(0,1fr)_auto_1.5rem] gap-x-(--layout-sm) px-(--layout-md) data-[highlight=target]:bg-accent-ink/15 data-[highlight=source]:bg-role-research/10" style={lines ? { paddingLeft: gutter } : undefined}>
              {lines && <span className="absolute inset-y-0 left-0" style={{ width: gutter }}>
                <DependencyLines tracks={tracks} index={index} rows={rows} />
              </span>}
              <AgentReply agent={agent} label={agentKey(agent, index)} onSelect={onSelect}>
                <span title={status.text} className={`${status.ink} figures-table`}>{agentKey(agent, index)}</span>
                <span className="flex min-w-0 items-center gap-(--layout-gap)">
                  <AgentRoleIcon agent={agent} />
                  <span className={`truncate group-enabled:group-hover:underline text-white ${running ? 'emphasis-strong' : ''}`}>{agentLabel(agent, rows)}</span>
                </span>
                <span className="sr-only">{status.text}</span>
                {update && (
                  <span className="col-start-2 min-w-0 line-clamp-1 whitespace-normal text-left type-trace-detail text-dialog-hint [overflow-wrap:anywhere]">
                    <RowNote>{update}</RowNote>
                  </span>
                )}
              </AgentReply>
              <span className="col-start-2 row-start-1 flex items-center gap-(--layout-xs) whitespace-nowrap figures-table">
                <span aria-hidden="true" className="relative h-1.5 w-[clamp(3rem,16vw,12rem)] bg-edge">
                  {bars.get(agent.session_id)?.map(part => (
                    <LanePart key={`${part.start}-${part.isWaiting}`} bar={part} ink={BAR_INK[part.status ?? status.text]} />
                  ))}
                </span>
                <TimeLabel style={{ width: `${timeWidth}ch` }} className={`text-right ${running ? status.ink : 'text-dialog-hint'}`}>{times[index]}</TimeLabel>
              </span>
            </li>
          );
        })}
      </ul>
      {!dock && graph}
    </div>
  );
}

function AgentTable(props: TableProps) {
  const isWide = useWide();
  const view = useContext(TeamView);
  if (view === 'mix') return <TeamTree {...props} />;
  if ((view === 'codex' || view === 'claude') && !props.isTimeline) {
    return <ActivityRows {...props} tree={view === 'claude'} />;
  }
  if (view === 'focus' && !props.isTimeline) return <FocusTable {...props} />;
  if (props.isTimeline && hasTimeline(props.rows, props.leader)) return <TeamChart {...props} />;
  const table = { ...props, leader: props.leader?.note ? props.leader : undefined };
  return isWide ? <WideAgentTable {...table} /> : <PhoneAgentTable {...table} />;
}

// The end of the first line of a phone row: the status, then the time last.
function PhoneEnd({ status, time }: { status: { text: string; ink: string }; time?: string }) {
  return (
    <span className="order-3 flex items-baseline justify-end gap-(--layout-gap) whitespace-nowrap" data-phone-end>
      {time && <TimeLabel className="order-last text-dialog-hint">{time}</TimeLabel>}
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
                <TimeLabel className="text-right text-dialog-hint">{time === undefined ? '' : formatAgentTime(time)}</TimeLabel>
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
      <TimeLabel className="text-right text-dialog-hint">{leaderTime(times)}</TimeLabel>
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
              <TimeLabel className="text-right text-dialog-hint">
                {formatAgentTime(times.total)}
                {times.waited > 0 && <span className="max-sm:hidden"> {leaderWaited(times)}</span>}
              </TimeLabel>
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
                  <TimeLabel className="text-right text-dialog-hint">{time === undefined ? '' : formatAgentTime(time)}</TimeLabel>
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
export function TurnAgents({ agents, onOpen, leader, clock, placement = 'transcript', isTimeline, dockStages }: TeamProps & {
  dockStages?: StageControl;
  /** The dock above the composer while the team works, or the turn of the transcript after. */
  placement?: 'dock' | 'transcript';
  /** The dock owns the timeline switch of its teams; the transcript owns its own. */
  isTimeline?: boolean;
}) {
  const view = useContext(TeamView);
  const mix = view === 'mix';
  const framed = view !== 'original';
  const stages = useTeamStages();
  const [isOwnTimeline, setOwnTimeline] = useChunkDisclosure('team-timeline');
  const [isOpen, setOpen] = useChunkDisclosure('team-open');
  const body = useId();
  const { fold, closing, opened } = useTranscriptFold();
  function toggleTeam() {
    if (isOpen) closing();
    setOpen(value => !value);
  }
  const line = useId();
  const now = useClock(teamRunning(agents, leader));
  if (agents.length === 0) return null;
  const rows = spawnOrder(agents);
  const table = <AgentTable stageControl={dockStages ?? stages} dock={placement === 'dock'} rows={rows} now={now} onSelect={onOpen} isTimeline={isTimeline ?? isOwnTimeline} leader={leader} />;
  const isTimelineOn = isOpen && isOwnTimeline;
  const toggle = !mix && isOpen && hasTimeline(rows, leader) ? (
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
  if (placement === 'dock') return table;
  const layout = teamLayout(mix, framed);
  return (
    <section
      aria-label="Subagents"
      // The same 16px gap as between a note and its digest row, above and below the team. No frame: the
      // line reads like a digest row, and the open table hangs under its word.
      className={layout.section}
      data-transcript-part
    >
      {/* The fold control lies under the whole line, so the timeline control can stand inside it. */}
      {mix ? (
        <TeamDigest stages={stages} clock={clock} agents={rows} open={isOpen} body={body} onToggle={toggleTeam} />
      ) : (
        <div className={`relative flex min-w-0 items-baseline gap-(--layout-gap) py-(--layout-xs) ${framed ? "px-(--layout-md)" : ""}`}>
          <Button
            type="button"
            aria-expanded={isOpen}
            aria-controls={body}
            aria-labelledby={`${line}-team ${line}-time`}
            onClick={toggleTeam}
            variant="team-fold"
          />
          <span className="pointer-events-none relative flex min-w-0 flex-1 items-baseline gap-(--layout-gap)">
            <ChevronIcon open={isOpen} className={`size-3 shrink-0 text-dialog-hint ${MARK_NUDGE}`} />
            <TeamLine agents={rows} clock={clock} action={toggle} labelId={line} />
          </span>
        </div>
      )}
      {/* Rows start under `TEAM`: past the chevron and its gap, less the own inset of a wide row. A phone
          chart cancels the inset on the left only; on the right it ends with the line. */}
      <CollapsibleContent ref={fold} id={body} open={isOpen} className={layout.body} onOpened={opened}>
        {table}
      </CollapsibleContent>
    </section>
  );
}

function teamLayout(mix: boolean, framed: boolean) {
  return {
    section: mix ? "w-full mb-(--layout-xs) face-app type-team text-white" : framed ? "border border-edge-strong bg-panel face-app type-team text-white" : "my-(--layout-lg) face-app type-team text-white",
    body: mix ? "pl-(--layout-indent)" : framed ? "border-t border-edge-strong px-(--layout-md) sm:px-0" : "pl-(--layout-indent) [&_[data-team-chart]]:mr-0",
  };
}

function teamRunning(agents: TeamProps['agents'], leader: TeamProps['leader']) {
  return agents.some((agent) => agent.status === 'running') || (leader != null && leader.end == null);
}
