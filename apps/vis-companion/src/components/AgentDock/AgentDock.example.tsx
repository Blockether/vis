import { useState } from 'react';
import { TeamView } from '@/components/AgentTeam/team-view';
import { Example, Row } from '@/design/Example';
import { live } from '@/test-data/team';
import { AgentDock, TeamPhase } from './AgentDock';

export const group = 'Transcript';

const startedAt = Date.now() - 350_000;
const clocks = new Map([['turn-2', { turn_id: 'turn-2', worked_ms: 60_000, busy_started_at: startedAt + 60_000 }]]);
const settled = live.slice(0, 1);
// The composer under the dock draws its lower edge.
const dock = 'w-full min-w-0 sm:border-b sm:border-field-edge';

export default function AgentDockExample() {
  const [opened, setOpened] = useState<string>();
  const open = (sid: string) => setOpened(live.find((agent) => agent.session_id === sid)?.title);
  return (
    <Example component="AgentDock" summary="The subagents of the running turn, folded to one line under its phase line.">
      <Row label="team at work">
        <div className={dock}>
          <TeamView.Provider value="mix">
            <AgentDock agents={live} sid="leader" runningTurnId="turn-2" clocks={clocks} onOpen={open}
              renderPhase={() => <TeamPhase phase="Waiting for agents" iteration={4} startedAt={startedAt} />} />
          </TeamView.Provider>
        </div>
      </Row>
      <Row label="team done">
        <div className={dock}>
          <TeamView.Provider value="mix">
            <AgentDock agents={settled} sid="leader" runningTurnId="turn-2" onOpen={open}
              renderPhase={() => <TeamPhase phase="Vis is writing" iteration={5} />} />
          </TeamView.Provider>
        </div>
      </Row>
      <Row label="no team">
        <div className={dock}>
          <AgentDock agents={[]} sid="leader" onOpen={open} renderPhase={() => <TeamPhase phase="Vis is thinking" iteration={1} />} />
        </div>
      </Row>
      <p role="status" className="type-ui text-dialog-hint">{opened ? `Opened: ${opened}` : 'Press Team, then the arrow of an agent.'}</p>
    </Example>
  );
}
