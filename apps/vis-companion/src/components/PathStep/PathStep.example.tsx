import { Example, Row } from '@/design/Example';
import type { AgentsAgent } from '@/lib/wire.generated';
import { LEADER_STEP, agentStep } from './agent-path';
import { PathStep } from './PathStep';

export const group = 'Transcript';

const base: AgentsAgent = {
  session_id: 's1', parent_id: 'leader', leader_id: 'leader', team_id: 'turn-1', status: 'running', iterations_used: 3,
  task: 'Fix the parser', title: 'Fix the parser', role: 'implement',
};
const path = [LEADER_STEP, agentStep(base), agentStep({ ...base, title: 'Check the parser', role: 'verify' })];
const step = 'min-w-0 type-pane-heading emphasis-heading text-white';

export default function PathStepExample() {
  return (
    <Example component="PathStep" summary="One step on the way to a subagent: its role, then its name.">
      <Row label="leader"><span className={step}><PathStep step={LEADER_STEP} /></span></Row>
      <Row label="each role">
        {(['research', 'implement', 'verify'] as const).map((role) => (
          <span key={role} className={step}><PathStep step={agentStep({ ...base, role })} /></span>
        ))}
      </Row>
      <Row label="no role word"><span className={step}><PathStep step={{ label: 'Fix the parser' }} /></span></Row>
      <Row label="path">
        <ol className={`flex flex-wrap items-center gap-x-(--layout-gap) ${step}`}>
          {path.map((item, depth) => (
            <li key={depth} className="flex min-w-0 items-center gap-x-(--layout-gap)">
              {depth > 0 && <span aria-hidden="true">→</span>}
              <span className="min-w-0"><PathStep step={item} /></span>
            </li>
          ))}
        </ol>
      </Row>
    </Example>
  );
}
