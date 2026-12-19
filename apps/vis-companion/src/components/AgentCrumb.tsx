import type { Subagent } from '../lib/types';
import { LEADER_INK, LEADER_ROLE, agentLabel, agentRole } from './AgentTeam';

/** One step of an agent path: the role word with its ink, then the name. The leader has only its role word. */
export type AgentStep = Readonly<{ role?: Readonly<{ text: string; ink: string }>; label?: string }>;

/** The header path of a subagent session, `LEADER → IMPLEMENT · Fix parser`, and the session it opens. */
export type AgentPath = Readonly<{ parentId: string; parent: AgentStep; self: AgentStep }>;

/** Where ← and → go from session `sid`: its parent, or the child that works, else the newest child. */
export function agentHop(
  key: string,
  sid: string,
  parentId: string | undefined,
  agents: readonly Subagent[],
): string | undefined {
  if (key === 'ArrowLeft') return parentId;
  if (key !== 'ArrowRight') return undefined;
  const children = agents.filter((agent) => agent.parent_id === sid);
  const running = children.filter((agent) => agent.status === 'running');
  return (running.at(-1) ?? children.at(-1))?.session_id;
}

/** True when ← and → belong to the focused element: a field, a scroller, a menu or a dialog. */
export function arrowsTaken(target: EventTarget | null): boolean {
  // An empty composer moves no caret, so the arrows go to the team there.
  if (target instanceof HTMLTextAreaElement && target.value === '') return false;
  return target instanceof Element && !!target.closest(
    'input,textarea,select,[contenteditable=true],pre,table,[role=region],[role=slider],[role=tablist],[role=menu],[role=listbox],[role=dialog]',
  );
}

/** The step of the leader. */
export const LEADER_STEP: AgentStep = { role: { text: LEADER_ROLE, ink: LEADER_INK } };

/** The step of `agent`, a row of the team `agents`. */
export const agentStep = (agent: Subagent, agents: readonly Subagent[]): AgentStep => ({
  role: agentRole(agent),
  label: agentLabel(agent, agents),
});

/** One step of the path: the role word, then `·` and the name, like `IMPLEMENT · Fix parser`. */
export function PathStep({ step }: { step: AgentStep }) {
  return (
    <>
      {step.role && <span className={`casing-heading ${step.role.ink}`}>{step.role.text}</span>}
      {step.role && step.label && (
        <>
          {' '}
          <span className="text-dialog-hint">·</span>{' '}
        </>
      )}
      {step.label}
    </>
  );
}

/**
 * The header path of subagent session `sid`, like the TUI breadcrumb. A parent that is a known
 * child shows its own role and name; the leader shows as `LEADER`. Before the team rows arrive,
 * the session title names the agent, so the way back is there at once. The team rows of a child
 * session include the child itself, so an untitled child gets its `AN` from its team.
 */
export function agentPath(
  sid: string,
  agent: Readonly<{ parent_id?: string; leader_id: string }>,
  agents: readonly Subagent[],
  title: string,
): AgentPath | undefined {
  const parentId = agent.parent_id;
  if (!parentId) return undefined;
  const self = agents.find((row) => row.session_id === sid);
  const parent = parentId === agent.leader_id ? undefined : agents.find((row) => row.session_id === parentId);
  return {
    parentId,
    parent: parent ? agentStep(parent, agents) : LEADER_STEP,
    self: self ? agentStep(self, agents) : { label: title },
  };
}
