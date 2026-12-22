import { type ReactNode, useContext, useId, useState } from 'react';
import { blockBusyDetail, providerWaitDetail, type BlockBusy, type ProviderWait } from '../lib/running-turn';
import { TimeLabel } from './ui/time-label';
import { useClock } from '../lib/clock';
import { useCommands } from '../lib/command-registry';
import type { Subagent, TeamClock } from '../lib/types';
import { TeamView } from './team-view';
import { TeamDigest, TeamLine, TurnAgents, useTeamStages, type TeamProps } from './AgentTeam';
import { currentTurn, dockTeams, formatAgentTime, hasTimeline, longestClock } from './agent-team';
import { ChevronIcon, LoadingIcon, MARK_NUDGE, TimelineIcon } from './icons';
import { Button } from '@/components/ui/button';
import { CollapsibleContent } from '@/components/ui/collapsible';

export function TeamPhase({ phase, startedAt, wait, busy }: {
  phase: string;
  startedAt?: number;
  wait?: ProviderWait;
  busy?: BlockBusy;
}) {
  const now = useClock(startedAt !== undefined || !!wait || !!busy);
  const detail = wait ? providerWaitDetail(wait, now) : busy ? blockBusyDetail(busy, now) : null;
  return (
    <div data-live-phase className="min-w-0 select-none border border-b-0 border-edge-strong px-(--layout-md) face-app type-turn-meta emphasis-regular slant-aside text-code-duration">
      <div className="flex h-(--layout-header) items-center gap-(--layout-gap)" aria-hidden="true">
        <LoadingIcon className="size-3.5 shrink-0 text-white" />
        <span className="truncate">{phase}...</span>
        {startedAt !== undefined && (
          <TimeLabel clock transcript className="ml-auto shrink-0">{formatAgentTime(Math.max(0, now - startedAt))}</TimeLabel>
        )}
      </div>
      {detail && <div aria-hidden="true" className="truncate pb-(--layout-xs) pl-(--layout-counter) type-trace-detail text-footer-muted">{detail}</div>}
      <span className="sr-only" role="status">{phase}</span>
    </div>
  );
}

/**
 * The subagents of the running turn, above the composer, folded to one line: the time of
 * the team, from its stored clock (`clocks`, by leader turn). With several docked teams, the line
 * shows the longest time. The line opens the table of the team.
 * Timeline at the end of the line opens the table with the time bars of its agents. A team stays here while
 * one of its agents still works after its turn ended; then it stands in that turn of the
 * transcript.
 */
export function AgentDock({ agents, sid, runningTurnId, leader, clocks, renderPhase, ...team }: Omit<TeamProps, 'agents' | 'clock'> & {
  agents: readonly Subagent[];
  sid: string;
  renderPhase?: (joined: boolean) => ReactNode;
  runningTurnId?: string | null;
  clocks?: ReadonlyMap<string, TeamClock>;
}) {
  const stages = useTeamStages();
  const mix = useContext(TeamView) === 'mix';
  const [open, setOpen] = useState(false);
  const [isTimeline, setTimeline] = useState(false);
  const body = useId();
  const line = useId();
  const teams = dockTeams(agents, sid, runningTurnId);
  const times = teams.map((team) => clocks?.get(currentTurn(team[0])));
  const now = useClock(times.length > 1 && times.some((time) => time?.busy_started_at !== undefined));
  // The timeline control and C-x b l: a folded dock opens on the timeline.
  const switchTimeline = () => {
    const isOn = !(open && isTimeline);
    setTimeline(isOn);
    if (isOn) setOpen(true);
  };
  // C-x b a folds the dock; C-x t t opens it.
  useCommands({
    'toggle-agent-dock': teams.length > 0 && (() => setOpen((value) => !value)),
    'toggle-agent-timeline': !mix && teams.length > 0 && switchTimeline,
    'agent-team': teams.length > 0 && (() => setOpen(true)),
  });
  if (teams.length === 0) return renderPhase?.(false) ?? null;
  // One table for all docked teams, so each child has one row and one key. The leader of the
  // running turn heads it only when that turn started a team.
  const members = teams.flat();
  const clock = longestClock(times, now);
  const head = teams.some((team) => currentTurn(team[0]) === runningTurnId) ? leader : undefined;
  const toggle = !mix && hasTimeline(members, head) ? (
    <Button variant="team-timeline" aria-label="Timeline" title="Timeline" aria-pressed={open && isTimeline} onClick={switchTimeline}>
      <TimelineIcon className="size-3.5" />
    </Button>
  ) : undefined;
  const dock = (
    <section
      aria-label="Subagents of this turn"
      className={mix ? "relative z-10 w-full border border-edge-strong px-(--layout-md) face-app type-team text-white shadow-[0_4px_8px_-4px_rgb(0_0_0/0.35)]" : "mb-(--layout-compact) border border-edge-strong bg-panel face-app type-team text-white"}
      data-agent-dock
    >
      {/* The fold control lies under the whole line, so the timeline control can stand inside it. */}
      {mix ? (
        <TeamDigest stages={stages} dock clock={clock} agents={members} open={open} body={body} onToggle={() => setOpen(value => !value)} />
      ) : (
        <div className={"relative flex min-w-0 items-baseline gap-(--layout-gap) px-(--layout-md) py-(--layout-xs)"}>
          <Button
            type="button"
            aria-expanded={open}
            aria-controls={body}
            aria-labelledby={`${line}-team ${line}-time`}
            onClick={() => setOpen((value) => !value)}
            variant="team-fold"
          />
          <span className="pointer-events-none relative flex min-w-0 flex-1 items-baseline gap-(--layout-gap)">
            <ChevronIcon open={open} className={`size-3 shrink-0 text-dialog-hint ${MARK_NUDGE}`} />
            <TeamLine agents={members} clock={clock} action={toggle} labelId={line} />
          </span>
        </div>
      )}
      <CollapsibleContent id={body} open={open} className={mix ? "max-h-[55dvh] overflow-y-auto" : "max-h-[40dvh] space-y-(--layout-sm) overflow-y-auto border-t border-edge-strong px-(--layout-md) sm:px-0"}>
        <TurnAgents dockStages={stages} agents={members} placement="dock" isTimeline={isTimeline} leader={head} {...team} />
      </CollapsibleContent>
    </section>
  );
  return <>{renderPhase?.(mix)}{dock}</>;
}
