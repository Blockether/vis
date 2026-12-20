import {
  liveFraction, livePercent, nestedLiveNodes, type LiveNode, type LiveProgressNode,
  type LiveStatusNode, type LiveTone,
} from '../lib/live-view';

/**
 * The one line a run is worth while its picture is folded away: the newest status
 * it carries, else how far it has come. The terminal's collapsed row reads the
 * same way (`live-view/status-summary`), so a run says the same thing on both
 * surfaces.
 */
export function runSummary(nodes: LiveNode[]): string {
  const status = findNode(
    nodes,
    (node): node is LiveStatusNode => node.type === 'status' && node.text.trim() !== '',
  );
  if (status) return status.text;
  const progress = findNode(nodes, (node): node is LiveProgressNode => node.type === 'progress');
  const fraction = progress ? liveFraction(progress) : null;
  return fraction === null ? '' : `${livePercent(fraction)}%`;
}

/** The tone of the newest status, the state a pin or a folded row shows. */
export function runTone(nodes: LiveNode[]): LiveTone {
  return findNode(nodes, (node): node is LiveStatusNode => node.type === 'status')?.tone ?? 'idle';
}

/** Depth first, because a status inside a group still says what the run is doing. */
function findNode<T extends LiveNode>(
  nodes: LiveNode[],
  pick: (node: LiveNode) => node is T,
): T | undefined {
  for (const node of nodes) {
    if (pick(node)) return node;
    const inner = findNode(nestedLiveNodes(node), pick);
    if (inner) return inner;
  }
  return undefined;
}
