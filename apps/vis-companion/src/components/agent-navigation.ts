import type { AgentsAgent } from '../lib/wire.generated';

/** Where ← and → go from session `sid`: its parent, or the child that works, else the newest child. */
export function agentHop(
  key: string,
  sid: string,
  parentId: string | undefined,
  agents: readonly AgentsAgent[],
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
