import { useCallback, useContext, useMemo, useSyncExternalStore } from 'react';
import type { GatewayClient } from '@/lib/gateway';
import { SessionEventsContext } from '@/lib/session-events';
import { mergeAgents } from '@/lib/team-rows';
import type { AgentsAgent, AgentsTeamClock } from '@/lib/wire.generated';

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
