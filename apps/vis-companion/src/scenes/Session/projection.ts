import { createElement, useCallback, useEffect, useMemo } from 'react';
import { TurnAgents, type LeaderLane } from '@/components/AgentTeam/AgentTeam';
import {
  agentsByTurn,
  currentTurn,
  dockTeams,
  leaderLane,
  storedAgents,
  storedClocks,
} from '@/components/AgentTeam/agent-team';
import { useAgentTeam } from '@/hooks/useAgentTeam';
import { staleSteps, transcriptSteps } from '@/lib/transcript-store';
import { liveTranscriptTurn } from './live-turn';
import type { SessionParts } from './model';
import { overlayRecordingMetadata, recordingRows } from './recording-data';
import { OPENING_RAMP_MAX_MS } from './reading';
import { isRunningRow } from './turn-data';

export function useVisibleTurns({
  conversation: { turns, turnsFresh, applyFiled },
  turnState: {
    runningTurn, transcript, attachmentRows, recordingMetadata, openingTurn, setOpeningTurn,
  },
  transcriptWindow: { visibleTurnCount, hydratedTurnCount },
  historyOffset: { earlierRemaining },
  readingPlace: { jumpTarget, searchHit },
  scrollAnchors: { earlierTurnsRef, mountedTurnsRef },
}: Pick<SessionParts,
  'conversation' | 'turnState' | 'transcriptWindow' | 'historyOffset' | 'readingPlace' |
  'scrollAnchors'
>) {
  const runningTurnId = runningTurn?.id;
  // Which turns can be PAINTED at all, measured BEFORE the render window.
  //
  // A running turn is ALSO persisted as a bare 'running' row, and that row is
  // never drawn — the running-turn bubble owns it. Counting it in `turns.length`
  // still slid the window by one the moment the gateway wrote it, about five
  // seconds after send: the oldest turn on screen was unmounted, its markdown and
  // highlighting thrown away, and the transcript lost that turn's pixels under a
  // reader pinned to the end. That read as the whole screen flashing mid-send.
  const preservedTurns = useMemo(
    () =>
      turns.map((turn) => {
        const rows = overlayRecordingMetadata(
          recordingRows(attachmentRows.get(turn.turn_id), turn.attachments),
          recordingMetadata.get(turn.turn_id),
        );
        return rows !== turn.attachments ? { ...turn, attachments: rows } : turn;
      }),
    [turns, attachmentRows, recordingMetadata],
  );
  // A boolean, not `runningTurn`: that object changes with each streamed delta, and a new
  // list of every turn each time also rebuilt the outline and walked every row.
  const hasRunningTurn = runningTurn != null;
  const paintableTurns = useMemo(
    () =>
      preservedTurns.filter((turn) => {
        // A persisted 'running' row is a placeholder, not a result. Painted from
        // the cache — reopening a session you already left — it resurrects the
        // working spinner and its elapsed clock for a turn that has since been
        // cancelled or finished, until the refetch lands seconds later. Only a
        // transcript confirmed against the gateway this visit may show one.
        if (isRunningRow(turn) && !turnsFresh) return false;
        if (!hasRunningTurn) return true;
        // The running-turn bubble owns the one persisted row with its canonical id.
        if (runningTurnId && turn.turn_id === runningTurnId) return false;
        if (isRunningRow(turn)) return false;
        return true;
      }),
    [preservedTurns, hasRunningTurn, runningTurnId, turnsFresh],
  );
  // The first paint of a running turn has its open step. The opening page can cut through a
  // digest, so its other steps wait until each one is read, and then show together.
  const openingSteps = !!openingTurn && openingTurn.id === runningTurnId &&
    staleSteps(transcript, openingTurn.id).some((step) => step.position < openingTurn.from);
  if (openingTurn && !openingSteps) setOpeningTurn(null);
  useEffect(() => {
    if (!openingTurn) return;
    const timer = window.setTimeout(() => setOpeningTurn(null), OPENING_RAMP_MAX_MS);
    return () => window.clearTimeout(timer);
  }, [openingTurn, setOpeningTurn]);
  const paintFrom = openingSteps ? openingTurn.from : 0;
  const paintedRunningTurn = useMemo(
    () => {
      if (!runningTurn) return null;
      const steps = runningTurn.id ? transcriptSteps(transcript, runningTurn.id) : [];
      return applyFiled([liveTranscriptTurn(
        runningTurn, paintFrom ? steps.filter((step) => step.position >= paintFrom) : steps,
      )])[0];
    },
    [runningTurn, transcript, applyFiled, paintFrom],
  );

  const windowedTurns = paintableTurns.length;
  // A highlighted row must survive both the history window and the hydration
  // ramp, including a delayed update from before the search loaded its page.
  const pinnedTurnId = jumpTarget ?? searchHit?.id;
  const pinnedIndex = pinnedTurnId ? paintableTurns.findIndex((turn) => turn.turn_id === pinnedTurnId) : -1;
  const firstRequired = pinnedIndex < 0 ? windowedTurns : pinnedIndex;
  const visibleStart = Math.min(firstRequired, Math.max(0, windowedTurns - visibleTurnCount));
  const renderStart = Math.min(firstRequired, Math.max(visibleStart, windowedTurns - hydratedTurnCount));
  // Everything older than the first bubble on screen, wherever it lives.
  const earlierTotal = visibleStart + earlierRemaining;
  const visibleTurns = useMemo(
    () => paintableTurns.slice(renderStart),
    [paintableTurns, renderStart],
  );
  useEffect(() => {
    earlierTurnsRef.current = earlierTotal;
    mountedTurnsRef.current = visibleTurns.length;
  });

  return {
    runningTurnId, hasRunningTurn, paintableTurns, paintedRunningTurn, openingSteps, windowedTurns,
    pinnedTurnId, pinnedIndex, visibleStart, renderStart, earlierTotal, visibleTurns,
  };
}

export function useSessionTeam({
  route: { client, sid, onOpenSession },
  conversation: { turns },
  turnState: { running, runningTurn },
  visibleTurns: { runningTurnId, paintedRunningTurn },
}: Pick<SessionParts, 'route' | 'conversation' | 'turnState' | 'visibleTurns'>) {
  // Memoized rows keep their element IDENTITY across composer keystrokes
  // (prompt/caret state), so React bails out of the whole transcript subtree
  // instead of re-reconciling every turn wrapper on each keypress — that
  // reconciliation was what made `/` and `@` completion typing lag.
  // A persisted row can be stale relative to the gateway terminal frame. The
  // gateway's current-turn state is the sole liveness authority; transcript rows
  // are durable content and never keep work alive on their own.
  const turnsSettled = !running && (!runningTurn || runningTurn.status !== 'running');
  // What the composer may advertise as in-flight. `running` on its own is a latch:
  // set optimistically at submit, cleared by the terminal frame or the 5s
  // reconcile. Pairing it with the bubble's own status means a settled turn can
  // never leave a spinner and a growing elapsed counter in the footer.
  const activeWork = running && (!runningTurn || runningTurn.status === 'running');
  // Only ONE turn can be in flight per session, and when a running-turn bubble exists it
  // owns it. With a queue draining, the gateway starts the next turn while the
  // persisted row of the PREVIOUS one still reads `running` — rendered naively
  // that finished row kept its live ticker ("Vis is thinking (iter N)") alive
  // right above its own model/usage footer, so the ticker looked like it had
  // flown into the finished turn's meta line. A row is therefore live-eligible
  // only when it is the LAST visible row and no running-turn bubble is painting.
  // `hasRunningTurn` (above) is a boolean, not `runningTurn`, so streaming frames don't re-run the memo.
  // Subagents belong to the turn that started them, so each turn shows its own. The transcript
  // turn holds its team, so the team paints with its turn. The stream gives the current team.
  const stored = useMemo(() => storedAgents(turns), [turns]);
  const storedTimes = useMemo(() => storedClocks(turns), [turns]);
  const team = useAgentTeam(client, sid, stored, storedTimes);
  const agents = team.agents;
  const clocks = team.clocks;
  const teams = useMemo(() => agentsByTurn(agents), [agents]);
  // A team stands in the dock while its turn runs or an agent of it still works; then in its turn.
  const docked = useMemo(
    () => new Set(dockTeams(agents, sid, runningTurnId).map((members) => currentTurn(members[0]))),
    [agents, sid, runningTurnId],
  );
  // The leader lane of the running turn heads the chart of the dock.
  const runningLeader = useMemo(
    () => (paintedRunningTurn
      ? leaderLane(paintedRunningTurn.created_at, undefined, paintedRunningTurn.steps)
      : undefined),
    [paintedRunningTurn],
  );
  const teamFor = useCallback(
    (turnId: string | undefined, leader?: LeaderLane) => {
      const members = turnId && !docked.has(turnId) ? teams.get(turnId) : undefined;
      return members ? createElement(TurnAgents, {
        agents: members,
        onOpen: onOpenSession,
        leader,
        clock: clocks.get(turnId ?? ''),
      }) : undefined;
    },
    [teams, clocks, docked, onOpenSession],
  );

  return { turnsSettled, activeWork, team, agents, clocks, runningLeader, teamFor };
}
