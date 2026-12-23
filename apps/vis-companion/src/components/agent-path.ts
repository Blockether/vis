import type { AgentsAgent } from '../lib/wire.generated';
import { LEADER_INK, LEADER_ROLE, agentLabel, agentRole } from './agent-team';

/** One step of an agent path: the role word with its ink, then the name. The leader has only its role word. */
export type AgentStep = Readonly<{ role?: Readonly<{ text: string; ink: string }>; label?: string }>;

/** The step of the leader. */
export const LEADER_STEP: AgentStep = { role: { text: LEADER_ROLE, ink: LEADER_INK } };

/** The step of `agent`, a row of the team `agents`. */
export const agentStep = (agent: AgentsAgent, agents: readonly AgentsAgent[]): AgentStep => ({
  role: agentRole(agent),
  label: agentLabel(agent, agents),
});
