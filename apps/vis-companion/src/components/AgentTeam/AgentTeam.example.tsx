import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { AgentsAgent } from '@/lib/wire.generated';
import { TurnAgents } from './AgentTeam';
import { TeamView } from './team-view';

export const group = 'Transcript';

const START = Date.UTC(2026, 4, 3, 14);
const MINUTE = 60_000;
const member = { parent_id: 'leader', leader_id: 'leader', team_id: 'turn-1', iterations_used: 8 };
const agents: AgentsAgent[] = [
  { ...member, id: 'a1', session_id: 's1', title: 'Find the slow query', role: 'research', status: 'completed', task: 'Find the slow query',
    result: 'The session list reads `turns` once for each row.', created_at: START, started_at: START, finished_at: START + MINUTE, worked_ms: MINUTE },
  { ...member, id: 'a2', session_id: 's2', title: 'Read all turns in one query', role: 'implement', status: 'completed', after: ['a1'], task: 'Read all turns in one query',
    result: 'One query now reads all rows.', created_at: START, started_at: START + MINUTE, finished_at: START + 4 * MINUTE, worked_ms: 3 * MINUTE },
  { ...member, id: 'a3', session_id: 's3', title: 'Check the old database', role: 'verify', status: 'completed', outcome: 'failed', after: ['a1'], task: 'Check the old database',
    result: 'The old database has no index for this query.', created_at: START, started_at: START + MINUTE, finished_at: START + 2 * MINUTE, worked_ms: MINUTE },
  { ...member, id: 'a4', session_id: 's4', title: 'Measure again', role: 'verify', status: 'blocked', after: ['a2', 'a3'], task: 'Measure again', created_at: START },
];
const clock = { turn_id: 'turn-1', worked_ms: 4 * MINUTE };
const leader = { start: START, end: START + 5 * MINUTE, waits: [{ start: START + MINUTE / 2, end: START + 4 * MINUTE }], note: 'One check failed. The old database needs an index.' };

export default function AgentTeamExample() {
  const [opened, setOpened] = useState<string>();
  const open = (sid: string) => setOpened(agents.find((agent) => agent.session_id === sid)?.title);
  return (
    <Example component="AgentTeam" summary="The subagents of one turn: a line with the counts and the time, then one row for each agent.">
      <Row label="in a turn">
        <TeamView.Provider value="mix"><TurnAgents agents={agents} clock={clock} leader={leader} onOpen={open} /></TeamView.Provider>
      </Row>
      <Row label="open rows">
        <div className="w-full min-w-0 border border-edge type-team">
          <TeamView.Provider value="mix"><TurnAgents agents={agents} placement="dock" onOpen={open} /></TeamView.Provider>
        </div>
      </Row>
      <Row label="in an export"><div className="w-full min-w-0"><TurnAgents agents={agents} clock={clock} leader={leader} onOpen={open} /></div></Row>
      <Row label="timeline">
        <div className="w-full min-w-0 face-app type-team"><TurnAgents agents={agents} placement="dock" isTimeline leader={leader} onOpen={open} /></div>
      </Row>
      <p role="status" className="type-ui text-dialog-hint">{opened ? `Opened: ${opened}` : 'Press the arrow of an agent to open its session.'}</p>
    </Example>
  );
}
